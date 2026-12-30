"""The commands, the client, the saved form and the protocol. commands.py [NAME ...]"""

import hashlib, pty, select
from cases import *


def answers(c, wait=20):
    k = c.connect(wait)
    k.ask("hello")
    return k


def serving(c):
    """The processes that serve this home."""
    listed = subprocess.run(["ps", "-ax", "-o", "pid=,command="], capture_output=True, text=True).stdout.splitlines()
    found = []
    for line in listed:
        pid, _, command = line.strip().partition(" ")
        # One that serves keeps its environment from others, so it is known by the socket.
        if command == BIN + " serve" and (int(pid) == c.holder() or c.holds(int(pid))):
            found.append(int(pid))
    return found


def holds(c, pid):
    try:
        with open("/proc/%d/environ" % pid, "rb") as f:
            return b"HOME=" + c.home.encode() + b"\0" in f.read()
    except OSError:
        return sys.platform != "linux" and pid == c.holder()


Chai.holds = holds


def a_command_of_a_plugin():
    c = Chai("command")
    pattern = r"```scheme\n(#!chai\n\(plugin \(hello command\)\)\n.*?)```"
    found = re.findall(pattern, read(REPO + "/docs/plugins.md"), re.S)
    os.makedirs(c.config + "/lib/hello")
    c.lib("hello/command", found[0])
    r = c.command("greet", "hello", "you", "all")
    assert r.returncode == 0 and r.stdout == "hello you all\n", r
    r = c.command("wave", "hello")
    assert r.returncode == 1 and "it is: chai greet hello" in r.stderr, r
    r = c.command("greet", "nobody")
    assert r.returncode == 1 and "the plugin nobody gives no command" in r.stderr, r
    assert not c.holder(), "a command started Chai"


def started_in_the_background():
    c = Chai("background")
    env = dict(
        c.env,
        OF_THE_STARTER="passed",
        SSH_AUTH_SOCK="/tmp/agent",
        ANTHROPIC_API_KEY="s3cret",
        TERM="xterm",
        EDITOR="vim",
        TMUX="/tmp/tmux",
    )
    r = c.command("start", env=env)
    assert r.returncode == 0 and r.stdout == "" and r.stderr == "", r
    pid = c.holder()
    assert pid and os.getsid(pid) != os.getsid(0), "it is in its starter's session"
    assert c.command("start").returncode == 0 and c.holder() == pid, "a second start changed something"
    k = answers(c)
    begin(c, k, "a", script("x", [tool("bash", command="env")]))
    c.rest()
    text = list(results(c, "a").values())[0]["text"]
    given = dict(line.split("=", 1) for line in text.splitlines() if "=" in line)
    assert given.get("OF_THE_STARTER") == "passed" and given.get("SSH_AUTH_SOCK") == "/tmp/agent", text
    assert given.get("HOME") == c.home and "PATH" in given, text
    # What is the terminal's or the editor's is left out, and so is a vendor's key.
    assert not {"TERM", "EDITOR", "TMUX", "ANTHROPIC_API_KEY"} & set(given) and "s3cret" not in text, text
    # Its starter's whole process group ends, and it goes on.
    c.end()
    p = subprocess.Popen(
        ["sh", "-c", '"$0" start && sleep 60', BIN],
        env=c.env,
        start_new_session=True,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    answers(c)
    os.killpg(p.pid, signal.SIGHUP)
    p.wait()
    time.sleep(0.3)
    answers(c).close()


def two_start_at_once():
    c = Chai("atonce")
    for round in range(4):
        starters = [
            subprocess.Popen(
                [BIN, "start"],
                env=c.env,
                stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
            )
            for i in range(2 + round)
        ]
        for p in starters:
            said = p.communicate(timeout=60)
            assert p.returncode == 0, said
        assert len(serving(c)) == 1, serving(c)
        answers(c).close()
        c.end()
    assert "another Chai uses" not in read(c.data + "/log"), read(c.data + "/log")
    # One that is started by hand holds the folder, and a start waits for it.
    c.start()
    answers(c)
    assert c.command("start").returncode == 0 and serving(c) == [c.p.pid]
    second = c.command("serve")
    assert second.returncode == 1 and "another Chai uses" in second.stderr, second


def a_start_says_why_it_did_not():
    c = Chai("why", install=False)
    r = c.command("start")
    assert r.returncode == 1 and "there is no " + c.config + "/init.ss" in r.stderr, r
    c.configure()
    os.makedirs(c.data, exist_ok=True)
    db = sqlite3.connect(c.data + "/sessions.db")
    db.executescript("CREATE TABLE session(x); PRAGMA application_id = %d;" % 0x43686169 + " PRAGMA user_version = 2;")
    db.close()
    r = c.command("start", timeout=60)
    assert (
        r.returncode == 1 and "Chai did not start" in r.stderr and "written by a newer Chai, in form 2" in r.stderr
    ), r


def the_saved_form():
    """What is newer, from elsewhere or damaged is refused, said, and left as it was."""
    c = Chai("form")
    c.start()
    k = answers(c)
    begin(c, k, "good", "hello")
    begin(c, k, "bad", "hello")
    c.rest()
    c.kill()
    path = c.data + "/sessions.db"
    db = sqlite3.connect(path)
    assert db.execute("PRAGMA user_version").fetchone() == (1,) and db.execute("PRAGMA application_id").fetchone() == (
        0x43686169,
    )
    db.execute("PRAGMA wal_checkpoint(TRUNCATE)")
    db.close()
    with open(path, "rb") as f:
        good = f.read()

    def refused(expected, *changes, contents=None):
        for name in ("-wal", "-shm"):
            if os.path.exists(path + name):
                os.remove(path + name)
        with open(path, "wb") as f:
            f.write(good if contents is None else contents)
        if changes:
            db = sqlite3.connect(path)
            for change in changes:
                db.execute(change)
            db.commit()
            db.execute("PRAGMA wal_checkpoint(TRUNCATE)")
            db.close()
        with open(path, "rb") as f:
            before = hashlib.sha256(f.read()).hexdigest()
        r = c.command("serve", timeout=60)
        assert r.returncode == 1 and expected in r.stderr and "nothing was changed" in r.stderr, (expected, r)
        with open(path, "rb") as f:
            assert hashlib.sha256(f.read()).hexdigest() == before, "%s: it was written to" % expected

    refused("was written by a newer Chai, in form 7", "PRAGMA user_version = 7")
    refused("says that it has form 0", "PRAGMA user_version = 0")
    refused("was not made by this Chai", "PRAGMA application_id = 0")
    refused("cannot be read", contents=b"This is not a database, though it is long enough to be taken for one. " * 100)
    refused("is damaged", contents=good[:4096] + b"\xff" * (len(good) - 4096))

    # A damaged record closes its session and no other.
    for body, why in (
        ('{"from":"user"}', "a message record needs text"),
        ('{"from":1,"text":"x"}', "the from of a message record cannot be 1"),
        ("not JSON", "session bad is damaged at record 2"),
    ):
        for name in ("-wal", "-shm"):
            if os.path.exists(path + name):
                os.remove(path + name)
        with open(path, "wb") as f:
            f.write(good)
        db = sqlite3.connect(path)
        db.execute("UPDATE record SET body = ? WHERE session = 'bad' AND type = 'message'", (body,))
        db.execute("UPDATE session SET busy = 1 WHERE id = 'bad'")
        db.commit()
        db.close()
        c.start()
        k = answers(c)
        try:
            k.ask("state", session="bad")
            raise AssertionError("a damaged session was read")
        except RuntimeError as e:
            assert why in str(e) and "damaged at record 2" in str(e), e
        k.ask("send", session="good", id="after" + why, text="still here")
        c.rest_of("good")
        assert why in c.errors(), c.errors()
        assert c.records_raw("bad") == 6, "a damaged session was written to"
        c.kill()


def rest_of(c, session, wait=20):
    end = time.time() + wait
    while c.rows("SELECT busy FROM session WHERE id = ?", session) != [(0,)]:
        assert time.time() < end, "still busy"
        time.sleep(0.02)


Chai.rest_of = rest_of
Chai.records_raw = lambda c, session: c.rows("SELECT count(*) FROM record WHERE session = ?", session)[0][0]


def the_protocol():
    c = Chai("protocol").start()
    k = answers(c)

    def error(do, expected, **fields):
        try:
            k.ask(do, **fields)
            raise AssertionError("%s %s was taken" % (do, fields))
        except RuntimeError as e:
            assert expected in str(e), (do, fields, e)

    error("fly", 'there is no request "fly"')
    error("send", "the request needs")
    error("send", "the request needs text", session="a", id="m")
    error("watch", "there is no session a", session="a")
    error("send", "there is no such session", session="a", id="m", text="x")
    error("create", "a created record needs folder", session="a", about={})
    error("create", "the folder of a created record cannot be", session="a", about={"folder": "relative"})
    error("create", "a created record has no colour", session="a", about={"folder": "/tmp", "colour": "blue"})
    for name in ("", "..", "a/b", "a b"):
        error("create", "cannot name a session", session=name, about={"folder": "/tmp"})
    k.ask("create", session="a", about={"folder": c.home})
    k.ask("create", session="a", about={"folder": "/elsewhere"})
    assert [x["about"]["folder"] for x in k.ask("list")["sessions"]] == [c.home]
    error("stop", "the request needs turn", session="a", id="s", turn="now")
    error("label", "there is no record 9", session="a", id="l", on=9, text="x")
    error("answer", "this waits for no answer", session="a", question=1, text="x")
    error("move", "no place to go on from", session="a", id="v", **{"from": 1, "to": 7})
    error("fork", "cannot name a session", session="a", at=1, new="x/y")
    for line in (b"not JSON\n", b"[1]\n", b"7\n"):
        s = socket.socket(socket.AF_UNIX)
        s.connect(c.data + "/socket")
        s.settimeout(10)
        s.sendall(line)
        assert s.recv(100) == b"", "%r did not end its connection" % line
        s.close()
    k.ask("hello")
    assert not [l for l in c.errors().splitlines() if l.startswith("! ")], c.errors()


class Terminal:
    """chai in a terminal of its own."""

    def __init__(self, c, *arguments, cwd=None):
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            os.chdir(cwd or c.home + "/work")
            os.execve(BIN, [BIN, *arguments], c.env)
        self.seen = ""

    def type(self, line):
        os.write(self.fd, line.encode() + b"\n")

    def until(self, *texts, wait=30):
        """Reads until each of TEXTS shows, in any order, after what was matched before."""
        end = time.time() + wait
        while not all(text in self.seen for text in texts):
            left = end - time.time()
            assert left > 0 and select.select([self.fd], [], [], left)[0], "no %r in: %r" % (texts, self.seen[-1500:])
            self.seen += os.read(self.fd, 4096).decode(errors="replace").replace("\r\n", "\n")
        self.seen = self.seen[max(self.seen.index(text) + len(text) for text in texts) :]

    def close(self):
        os.close(self.fd)
        os.waitpid(self.pid, 0)


def the_client_in_a_terminal():
    c = Chai("terminal")
    t = Terminal(c)
    t.until("(starting Chai)")
    t.type(":new main")
    t.type("hello there")
    t.until("You said: hello there\n-- done (6)")
    t.type("second")
    t.until("-- done (10)")
    t.type(":move 7")
    t.until("you said: second", "-- back to 6")
    t.type(":label 5 start")
    t.until("-- 5 is called start")
    t.type(":label 5")
    t.until("-- 5 has no name now")
    t.type(":fork 2 other")
    t.until("you said: hello there")
    t.type(script("done", [tool("ask", question="Which?")]))
    t.until("? Which?")
    t.type(":answer the  blue one")
    t.until("= done: the  blue one")
    t.until("-- done")
    t.type(script("never", [tool("bash", command="sleep 30")]))
    t.until("  * bash")
    t.type(":stop")
    t.until("-- stopped")
    t.type(":list")
    t.until("  other")
    t.type(":open other")
    t.type(":open main")
    t.until("> hello there")
    t.type(":nonsense")
    t.until(":restart [now]")
    t.type(":move")
    t.until("A line is sent as a message")
    t.type(":open nothing")
    t.until("there is no session nothing")
    t.type(":open main")
    pid = c.holder()
    t.type(":restart")
    t.until("(Chai is not there")
    time.sleep(0.5)
    t.type("after the restart")
    t.until("You said: after the restart")
    assert c.holder() == pid, "a restart is in the same process"
    # The terminal goes, as when its window is closed.
    t.close()
    time.sleep(0.3)
    answers(c).close()
    assert c.holder() == pid

    t = Terminal(c, "main")
    t.until("You said: after the restart")
    assert "(starting Chai)" not in t.seen
    t.type(":quit")
    os.waitpid(t.pid, 0)
    answers(c).close()

    t = Terminal(c, "--help")
    t.until("talk with Chai about SESSION")
    t.until("service install")
    t.close()


CASES = [
    started_in_the_background,
    two_start_at_once,
    a_start_says_why_it_did_not,
    the_saved_form,
    the_protocol,
    the_client_in_a_terminal,
    a_command_of_a_plugin,
]

if __name__ == "__main__":
    run(CASES)
