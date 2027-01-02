"""Starts Chai in a home of its own and talks to its socket as a client does. CHAI_ROOT names the folder of the homes,
else one is made and removed again; CHAI_STORE the folder of fetched libraries."""

import atexit, json, os, re, resource, shutil, signal, socket, sqlite3, subprocess, sys, tempfile, threading, time

# No program that a test starts can write a file without end, and fill the disk for everybody.
MOST_FILE = 300 * 1024 * 1024
resource.setrlimit(resource.RLIMIT_FSIZE, (MOST_FILE, MOST_FILE))

TESTS = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(TESTS)
BIN = os.path.realpath(os.path.join(REPO, "build/bin/chai"))
if "CHAI_ROOT" in os.environ:
    ROOT = os.environ["CHAI_ROOT"]
    os.makedirs(ROOT, exist_ok=True)
else:
    # Not under TMPDIR, as macOS's is too long for a socket's path.
    ROOT = tempfile.mkdtemp(prefix="chai-", dir="/tmp")
    # A home that a failure left is kept to be looked at.
    atexit.register(lambda: FAILED or shutil.rmtree(ROOT, ignore_errors=True))
FAILED = []
STORE = os.environ.get("CHAI_STORE", ROOT + "/store")

with open(REPO + "/init.example.ss") as f:
    INIT = re.sub(
        r"\(source (chai|kernel) \(git [^)]*\)\)",
        lambda m: '(source %s (local "%s"))' % (m[1], REPO if m[1] == "chai" else REPO + "/kernel"),
        f.read(),
    )
INIT += '(import (stand-in) (tasks))\n(options:set! models:model "stand-in/stand-in")\n'


def read(path):
    with open(path) as f:
        return f.read()


def write(path, text):
    with open(path, "w") as f:
        f.write(text)


def examples():
    """The plugins that docs/plugins.md shows, by name."""
    found = re.findall(r"```scheme\n(#!chai\n\(plugin ([^ )\n]+)\)\n.*?)```", read(REPO + "/docs/plugins.md"), re.S)
    return {name: text for text, name in found}


class Gone(Exception):
    pass


class Client:
    def __init__(self, path):
        self.s = socket.socket(socket.AF_UNIX)
        try:
            self.s.connect(path)
        except OSError:
            self.s.close()
            raise
        self.f = self.s.makefile("rb")
        self.answers, self.records, self.live, self.notices, self.signing = {}, {}, {}, [], []
        self.lock, self.number, self.gone, self.log = threading.Condition(), 0, False, None
        threading.Thread(target=self.read, daemon=True).start()

    def read(self):
        try:
            for line in self.f:
                if not line.endswith(b"\n"):
                    break
                m = json.loads(line)
                with self.lock:
                    if "answer" in m:
                        self.answers[m["answer"]] = m
                    elif "notice" in m:
                        self.notices.append((time.time(), m["notice"]))
                    elif "sign-in" in m or "sign-out" in m:
                        self.signing.append(m)
                    elif "live" in m:
                        key, text = self.live.get(m["session"], (None, ""))
                        if m["at"] == 0:
                            text = ""
                        self.live[m["session"]] = (m["asked"], text + m["live"])
                    else:
                        self.records.setdefault(m["session"], []).append(m)
                    if self.log:
                        self.log(m)
                    self.lock.notify_all()
        except OSError:
            pass
        with self.lock:
            self.gone = True
            self.lock.notify_all()

    def ask(self, do, wait=20, **fields):
        with self.lock:
            self.number += 1
            n = self.number
        try:
            self.s.sendall(json.dumps(dict(fields, do=do, number=n)).encode() + b"\n")
        except OSError:
            raise Gone()
        with self.lock:
            end = time.time() + wait
            while n not in self.answers:
                if self.gone:
                    raise Gone()
                if not self.lock.wait(max(0, end - time.time())) and time.time() > end:
                    raise TimeoutError(do)
            a = self.answers.pop(n)
        if "error" in a:
            raise RuntimeError(a["error"])
        return a

    def until(self, ready, wait=20):
        end = time.time() + wait
        with self.lock:
            while not ready():
                if self.gone:
                    raise Gone()
                if time.time() > end:
                    raise TimeoutError()
                self.lock.wait(min(0.2, max(0.001, end - time.time())))

    def close(self):
        self.s.shutdown(socket.SHUT_RDWR)
        with self.lock:
            while not self.gone:
                self.lock.wait(1)
        self.s.close()


class Chai:
    started = []

    def __init__(self, name, extra="", keep=False, install=True):
        self.home = ROOT + "/homes/" + name
        if not keep:
            shutil.rmtree(self.home, ignore_errors=True)
        self.config = self.home + "/.config/chai"
        os.makedirs(self.config + "/lib", exist_ok=True)
        os.makedirs(self.home + "/work", exist_ok=True)
        self.data = self.home + "/.local/share/chai"
        # Not the runner's own, which would reach the real service manager of whoever runs the tests.
        self.env = {name: os.environ[name] for name in ("PATH", "USER", "LANG", "CC", "SCHEME") if name in os.environ}
        self.env.update(
            HOME=self.home,
            CHAI_STORE=STORE,
            XDG_CONFIG_HOME=self.home + "/.config",
            XDG_DATA_HOME=self.home + "/.local/share",
            XDG_CACHE_HOME=self.home + "/.cache",
        )
        self.p, self.extra = None, None
        self.started.append(self)
        for f in ("stand-in.sls", "tasks.sls"):
            shutil.copy(TESTS + "/" + f, self.config + "/lib/")
        if install:
            self.configure(extra)

    def configure(self, extra="", init=None):
        text = (init or INIT) + extra
        if text != self.extra:
            write(self.config + "/init.ss", text)
            self.extra = text
            self.command("--install", timeout=900, check=True)

    def command(self, *arguments, timeout=60, check=False, **options):
        r = subprocess.run(
            [BIN, *arguments],
            env=options.pop("env", self.env),
            capture_output=True,
            text=True,
            timeout=timeout,
            stdin=options.pop("stdin", subprocess.DEVNULL),
            **options,
        )
        if check and r.returncode:
            raise Exception("chai %s: %s\n%s%s" % (" ".join(arguments), r.returncode, r.stdout, r.stderr))
        return r

    def lib(self, name, text):
        write(self.config + "/lib/%s.sls" % name, text)

    def start(self, **options):
        with open(self.home + "/err", "ab") as err:
            self.p = subprocess.Popen(
                [BIN, "serve"], env=self.env, stdin=subprocess.DEVNULL, stdout=err, stderr=err, cwd=self.home, **options
            )
        return self

    def errors(self):
        return read(self.home + "/err")

    def connect(self, wait=30):
        end = time.time() + wait
        while True:
            try:
                return Client(self.data + "/socket")
            except OSError:
                if time.time() > end:
                    raise
                if self.p and self.p.poll() is not None:
                    raise Gone("Chai ended by itself: %s\n%s" % (self.p.returncode, self.errors()[-3000:]))
                time.sleep(0.002)

    def kill(self):
        if self.p:
            self.p.kill()
            self.p.wait()
            self.p = None

    def holder(self):
        """The process that listens on the socket, or None. Only one that was started in this home can."""
        try:
            s = socket.socket(socket.AF_UNIX)
            s.connect(self.data + "/socket")
        except OSError:
            return None
        try:
            if sys.platform == "linux":
                return int.from_bytes(s.getsockopt(socket.SOL_SOCKET, socket.SO_PEERCRED, 12)[:4], sys.byteorder)
            return int.from_bytes(s.getsockopt(0, 2, 4), sys.byteorder)  # SOL_LOCAL, LOCAL_PEERPID
        finally:
            s.close()

    def processes(self):
        """What runs with this home: Chai, however it was started, and the commands that go on without it."""
        if sys.platform == "linux":
            found = []
            for pid in filter(str.isdigit, os.listdir("/proc")):
                try:
                    with open("/proc/%s/environ" % pid, "rb") as f:
                        if b"HOME=" + self.home.encode() + b"\0" in f.read():
                            found.append(int(pid))
                except OSError:
                    pass
            # Chai keeps its environment from other processes.
            found.append(self.holder())
            return [pid for pid in found if pid and pid != os.getpid()]
        # Elsewhere the groups of the commands whose end is not noted, and Chai itself.
        found = [self.holder()] if self.holder() else []
        for folder, _, files in os.walk(self.data + "/calls"):
            if os.path.islink(folder + "/pid") and not os.path.islink(folder + "/status"):
                try:
                    found.append(-int(os.readlink(folder + "/pid")))
                except (OSError, ValueError):
                    pass
        return found

    def end(self):
        """Ends the Chai of this home and whatever it left running."""
        self.kill()
        for i in range(100):
            left = self.processes()
            if not left:
                break
            for pid in left:
                try:
                    os.killpg(-pid, signal.SIGKILL) if pid < 0 else os.kill(pid, signal.SIGKILL)
                except OSError:
                    pass
            time.sleep(0.05)
            if sys.platform != "linux":
                break

    def remove(self):
        self.end()
        shutil.rmtree(self.home, ignore_errors=True)

    def keep(self):
        """For a home in which a test failed."""
        FAILED.append(self.home)
        print("  its home is kept: %s" % self.home, flush=True)

    def rows(self, sql, *a):
        db = sqlite3.connect(self.data + "/sessions.db", timeout=20)
        try:
            return db.execute(sql, a).fetchall()
        finally:
            db.close()

    def records(self, session):
        return [
            dict(n=n, type=t, key=k, body=json.loads(b), time=tm)
            for n, t, k, b, tm in self.rows(
                "SELECT n, type, key, body, time FROM record WHERE session = ? ORDER BY n", session
            )
        ]

    def sessions(self):
        return [r[0] for r in self.rows("SELECT id FROM session ORDER BY id")]

    def busy(self):
        return [r[0] for r in self.rows("SELECT id FROM session WHERE busy = 1")]

    def rest(self, wait=60):
        end = time.time() + wait
        while self.busy():
            if time.time() > end:
                raise TimeoutError("still busy: %s" % self.busy())
            time.sleep(0.05)


def text_of(body):
    """The text of a reply's record."""
    return "".join(p["text"] for p in body["parts"] if p["type"] == "text")


def calls_of(body):
    """The calls of a reply's record that are run, as alists of name and arguments."""
    if body["stop"] != "tool-calls":
        return []
    found = []
    for p in body["parts"]:
        if p["type"] == "tool-call":
            try:
                arguments = json.loads(p["arguments"] or "{}")
            except ValueError:
                arguments = {"invalid_json": p["arguments"]}
            found.append({"name": p["name"], "arguments": arguments})
    return found


def tool(name, **arguments):
    return {"name": name, "arguments": arguments}


def script(say, *steps):
    return json.dumps({"steps": list(steps), "say": say})


def tell_what_stands(c):
    """What a failure leaves to be looked at, as the home it happened in is removed."""
    try:
        busy = c.busy()
        for session in busy:
            print("  %s is busy:" % session)
            for r in c.records(session)[-8:]:
                print("    ", json.dumps(r)[:300])
        if busy and c.holder():
            k = c.connect()
            for session in busy:
                print("  state:", k.ask("state", session=session))
            k.ask("create", session="what-stands", about={"folder": c.home})
            k.ask("send", session="what-stands", id="m", text=script("x", [tool("tasks")]))
            time.sleep(3)
            print(*[r["body"]["text"] for r in c.records("what-stands") if r["type"] == "ended"])
        print("  Chai said:", *c.errors().splitlines()[-15:], sep="\n    ")
    except (OSError, sqlite3.Error, Gone, TimeoutError, RuntimeError) as e:
        print("  nothing to tell: %s" % e)


def small_disk_to_be_had():
    """Whether this system lets a user mount a file system of his own, which it does in a namespace of his."""
    return sys.platform == "linux" and subprocess.run(["unshare", "-rm", "true"], capture_output=True).returncode == 0


def on_a_small_disk(script, case):
    """CASE of SCRIPT, run where it may mount a small file system of its own, with mount_small."""

    def inside():
        if not small_disk_to_be_had():
            print("  SKIPPED %s: no file system of its own to be had here" % case.__name__)
            return
        r = subprocess.run(
            ["unshare", "-rm", sys.executable, os.path.abspath(script), "--inside", case.__name__],
            env=dict(os.environ, CHAI_ROOT=ROOT, CHAI_STORE=STORE),
            timeout=300,
        )
        if r.returncode:
            FAILED.append(ROOT)
        assert r.returncode == 0, "it failed on the small disk"

    inside.__name__ = case.__name__
    return inside


def mount_small(path, size="100m"):
    os.makedirs(path, exist_ok=True)
    subprocess.run(["mount", "-t", "tmpfs", "-o", "size=" + size, "tmpfs", path], check=True)


def run(cases):
    """Runs the cases named on the command line, or all, and exits with how many failed."""
    import traceback

    failed = 0
    for case in cases:
        if len(sys.argv) > 1 and case.__name__ not in sys.argv[1:]:
            continue
        t = time.time()
        try:
            case()
            print("PASSED %s, %.0f s" % (case.__name__, time.time() - t), flush=True)
        except Exception as e:
            traceback.print_exc()
            print("FAILED %s: %s: %s" % (case.__name__, type(e).__name__, str(e)[:600]), flush=True)
            for c in Chai.started:
                tell_what_stands(c)
                c.keep()
                c.end()
            failed += 1
        else:
            for c in Chai.started:
                c.remove()
        Chai.started.clear()
    sys.exit(failed)
