"""Runs the program, and a client of it written apart from its Scheme code."""
import hashlib, json, os, random, shutil, signal, socket, sqlite3, subprocess, sys, tempfile, time

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
PROGRAM = os.environ.get("PROGRAM", os.path.join(ROOT, "build/bin/chai"))
DIE = os.path.join(ROOT, "build/tests/die.so")


class Gone(Exception):
    pass


class Refused(Exception):
    pass


class Client:
    def __init__(self, path, **hello):
        self.socket = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        try:
            self.socket.connect(path)
        except OSError as e:
            raise Gone(str(e))
        self.held, self.next_id, self.notes = b"", 0, []
        self.hello = self.call("hello", protocol=1, **hello)

    def message(self, timeout=30):
        while b"\n" not in self.held:
            self.socket.settimeout(max(timeout, 0.001))
            try:
                got = self.socket.recv(1 << 16)
            except (TimeoutError, socket.timeout):
                raise TimeoutError()
            except OSError as e:
                raise Gone(str(e))
            if not got:
                raise Gone("end of file")
            self.held += got
        line, self.held = self.held.split(b"\n", 1)
        return json.loads(line)

    def send(self, method, **params):
        self.next_id += 1
        try:
            self.socket.settimeout(30)
            self.socket.sendall((json.dumps({"jsonrpc": "2.0", "id": self.next_id, "method": method, "params": params}) + "\n").encode())
        except OSError as e:
            raise Gone(str(e))
        return self.next_id

    def call(self, method, timeout=30, **params):
        wanted = self.send(method, **params)
        while True:
            m = self.message(timeout)
            if m.get("id") == wanted:
                if "error" in m:
                    raise Refused(m["error"]["code"], m["error"]["message"], m["error"].get("data"))
                if method == "watch":  # what came before the reply is of an earlier watch
                    self.notes = [n for n in self.notes if n.get("params", {}).get("session") != params["session"]]
                return m["result"]
            self.notes.append(m)

    def go_on(self, session, **k):
        return self.call("continue", session=session, turn=self.call("state", session=session)["turn"], **k)

    def note(self, timeout=30):
        return self.notes.pop(0) if self.notes else self.message(timeout)

    def close(self):
        self.socket.close()


def text_of(parts):
    return "".join(p.get("text", "") for p in parts if p["type"] == "text")


class View:
    """What a client that shows a session has: its records, its state and the text not yet in a record."""

    def __init__(self):
        self.records, self.state, self.live, self.problems, self.deleted = [], None, {}, [], False

    def take(self, m):
        p = m["params"]
        if m["method"] == "record":
            r = p["record"]
            if r["n"] != len(self.records) + 1:
                self.problems.append("record %d after %d" % (r["n"], len(self.records)))
            self.records.append(r)
            self.settle_live(r)
        elif m["method"] == "state":
            self.state = p["state"]
            if self.state.get("through", 0) > len(self.records):
                self.problems.append("a state ahead of the records")
        elif m["method"] == "live":
            text, _, _ = self.live.get(p["key"], ("", None, None))
            if p["at"] > len(text) and p["kind"] != "output":
                self.problems.append("a hole in live text")
            self.live[p["key"]] = (text[:p["at"]] + p["text"], p["kind"], p.get("name"))
        elif m["method"] == "deleted":
            self.deleted = True

    def settle_live(self, r):
        b = r["body"]
        if r["type"] == "message":
            for i, part in enumerate(b["reply"]["parts"]):
                shown = self.live.get("%s.%d" % (b["asked"], i))
                whole = part.get("text", part.get("arguments", ""))
                if shown and not whole.startswith(shown[0]):
                    self.problems.append("shown text is not in the saved message")
        if r["type"] == "tool-result":
            self.live.pop(b["call"], None)
        elif r["type"] in ("message", "message-abandoned", "context-opened", "model-started", "moved", "turn-ended"):
            self.live = {k: v for k, v in self.live.items() if v[1] == "output"}

    def place(self):
        return {"after": len(self.records), "id": self.records[-1]["id"]} if self.records else {}


class Vendor:
    def __init__(self, folder, faults=0, delay=0.002):
        self.log = os.path.join(folder, "vendor.jsonl")
        self.process = subprocess.Popen([sys.executable, os.path.join(HERE, "vendor.py"), self.log], stdin=subprocess.PIPE,
                                        stdout=subprocess.PIPE, env=dict(os.environ, MOCK_FAULTS=str(faults), MOCK_DELAY=str(delay)))
        self.port = int(self.process.stdout.readline())

    def entries(self):
        """As they arrived."""
        return sorted(map(json.loads, open(self.log)), key=lambda e: e["arrived"]) if os.path.exists(self.log) else []

    def stop(self):
        self.process.stdin.close()
        self.process.wait()


class Chai:
    """The program with folders of its own; SERVE runs it here, and COMMAND as its user would."""

    def __init__(self, faults=0, delay=0.002, init=None, base=None, wrap=(), **environment):
        # Not in /tmp, where others can have put skills, which Chai would ask about.
        self.base = base or tempfile.mkdtemp(prefix="chai-", dir="/var/tmp")
        self.vendor = Vendor(self.base, faults, delay)
        self.home, self.work, self.run = (os.path.join(self.base, n) for n in ("home", "work", "run"))
        for folder in (self.home, self.work, self.run):
            os.makedirs(folder, exist_ok=True)
        os.chmod(self.run, 0o700)
        self.data = os.path.join(self.home, ".local/share/chai")
        self.settings = os.path.join(self.home, ".config/chai")
        os.makedirs(self.settings, exist_ok=True)
        self.wrap, self.process, self.holder = list(wrap), None, None
        self.environment = {k: v for k, v in os.environ.items() if not k.startswith("XDG_")}
        self.environment.update(HOME=self.home, XDG_RUNTIME_DIR=self.run, MOCK_PORT=str(self.vendor.port), **environment)
        self.init(init or "")

    def socket_name(self):
        return hashlib.sha256((self.environment.get("XDG_DATA_HOME", self.home + "/.local/share") + "/chai").encode()).hexdigest()[:16]

    @property
    def socket(self):
        return os.path.join(self.run, "chai", self.socket_name())

    def init(self, text):
        with open(os.path.join(self.settings, "init.ss"), "w") as f:
            f.write('(load-plugin "%s/init.ss")\n%s\n' % (HERE, text))

    def small_disk(self, size):
        """Has the data on a filesystem of its own, which is in a namespace that outlives Chai."""
        disk = os.path.join(self.base, "disk")
        os.mkdir(disk)
        self.holder = subprocess.Popen(["unshare", "-Urm", "sh", "-c", 'mount -t tmpfs -o size=%s tmpfs "$1" && echo ready && exec sleep 1000' % size,
                                        "sh", disk], stdout=subprocess.PIPE)
        assert self.holder.stdout.readline() == b"ready\n"
        self.wrap = ["nsenter", "-t", str(self.holder.pid), "-U", "-m", "--preserve-credentials"]
        self.environment["XDG_DATA_HOME"] = disk
        seen = "/proc/%d/root%s" % (self.holder.pid, disk)
        self.data = seen + "/chai"
        return seen

    def command(self, *arguments, timeout=60, **extra):
        return subprocess.run([PROGRAM, *arguments], env=dict(self.environment, **extra), stdin=subprocess.DEVNULL,
                              capture_output=True, text=True, timeout=timeout)

    def serve(self, wait=True, die_at=None):
        extra = {"LD_PRELOAD": DIE, "DIE_AT": die_at} if die_at else {}
        self.log = open(os.path.join(self.base, "log"), "ab")
        self.process = subprocess.Popen(self.wrap + [PROGRAM, "serve"], env=dict(self.environment, **extra),
                                        stdin=subprocess.DEVNULL, stdout=self.log, stderr=self.log, start_new_session=True)
        if wait:
            self.wait()
        return self

    def answers(self):
        try:
            s = socket.socket(socket.AF_UNIX)
            s.connect(self.socket)
            s.close()
            return True
        except OSError:
            return False

    def wait(self, seconds=30):
        end = time.time() + seconds
        while not self.answers():
            if self.process.poll() is not None:
                if self.process.returncode == -signal.SIGKILL:
                    return
                raise RuntimeError("Chai ended: " + self.logged()[-2000:])
            if time.time() > end:
                raise RuntimeError("Chai did not start")
            time.sleep(0.002)

    def client(self, **hello):
        return Client(self.socket, **hello)

    def kill(self, how=signal.SIGKILL):
        if self.process:
            if self.process.poll() is None:
                self.process.send_signal(how)
            self.process.wait()

    def groups(self):
        """The process groups of the commands that have not ended."""
        found = []
        for folder, _, files in os.walk(os.path.join(self.data, "calls")):
            # Chai can have died while it made this folder, or took it away.
            if {"pid", "status"} <= set(files):
                try:
                    pid, status = (open(os.path.join(folder, name)).read().strip() for name in ("pid", "status"))
                except FileNotFoundError:
                    continue
                if pid and not status:
                    found.append(int(pid))
        return found

    def reboot(self):
        """Leaves what Chai finds after the machine was started again, whose number for this start cannot be changed. Gives the
        number that takes its place in what was saved, or None."""
        for g in self.groups():
            try:
                os.killpg(g, signal.SIGKILL)
            except ProcessLookupError:
                pass
        if not os.path.exists(self.data + "/sessions.db"):
            return None
        db = sqlite3.connect(self.data + "/sessions.db", isolation_level=None, timeout=20)
        found = db.execute("SELECT value FROM meta WHERE key = 'boot'").fetchall() if db.execute("SELECT 1 FROM sqlite_schema").fetchall() else []
        if not found:  # it was killed before it had saved any
            db.close()
            return None
        [(boot,)] = found
        earlier = "%s%012x" % (boot[:-12], random.getrandbits(48))
        db.execute("UPDATE meta SET value = ? WHERE key = 'boot'", (earlier,))
        db.execute("UPDATE record SET body = replace(body, ?, ?) WHERE type IN ('tool-started', 'work-started')", (boot, earlier))
        db.close()
        return boot, earlier

    def query(self, sql, *arguments):
        path = os.path.join(self.data, "sessions.db")
        if not os.path.exists(path):  # it was killed before it had made one
            return []
        db = sqlite3.connect(path, timeout=20)
        try:
            return db.execute(sql, arguments).fetchall()
        except sqlite3.OperationalError as e:
            if "no such table" in str(e):  # it was killed before it had made any
                return []
            raise
        finally:
            db.close()

    def records(self, session):
        return [dict(dict(n=n, id=i, type=t, version=ver, unknown=u, time=tm, body=json.loads(b)), **({"parent": p} if p else {})) for n, i, p, t, ver, u, tm, b in
                self.query("SELECT n, id, parent, type, version, unknown, time, body FROM record WHERE session = ? ORDER BY n", session)]

    def sessions(self):
        return [s for (s,) in self.query("SELECT id FROM session")]

    def logged(self):
        return open(os.path.join(self.base, "log"), errors="replace").read()

    def end_commands(self):
        """They outlive Chai, and a test that failed can have left some."""
        for pid in filter(str.isdigit, os.listdir("/proc") if os.path.isdir("/proc") else []):
            try:
                if (os.readlink("/proc/%s/cwd" % pid) + "/").startswith(self.base + "/"):
                    os.kill(int(pid), signal.SIGKILL)
            except OSError:
                pass
        for g in self.groups():
            try:
                os.killpg(g, signal.SIGKILL)
            except OSError:
                pass

    def remove(self):
        self.kill()
        self.end_commands()
        self.vendor.stop()
        if self.holder:
            self.holder.kill()
            self.holder.wait()
        shutil.rmtree(self.base, ignore_errors=True)


def until(client, view, ready, timeout=20):
    """Reads the client's notes into the view until ready(view)."""
    end = time.time() + timeout
    while view.state is None or not ready(view):
        if time.time() > end:
            raise TimeoutError("state %s, last %s" % (view.state, [r["type"] for r in view.records[-6:]]))
        try:
            view.take(client.note(max(0.001, end - time.time())))
        except TimeoutError:
            pass
    return view


def idle(view):
    return view.state is not None and view.state["activity"] == "idle" and view.state["through"] == len(view.records) and not view.state["queue"]


def script(id, *steps, **more):
    return json.dumps(dict(id=id, steps=list(steps), **more))


def tool(name, **args):
    return {"name": name, "args": args}


def kinds(records):
    return [r["type"] for r in records]


def results(records):
    return [(r["body"]["name"], r["body"]["outcome"], text_of(r["body"]["parts"])) for r in records if r["type"] == "tool-result"]
