"""chai service: with a fake systemctl and launchctl that write down what they were asked, so that nothing is installed.
`service.py real` uses the machine's own, in the runner's own home, and is for a machine that is thrown away."""

import plistlib, shlex
from cases import *

MAC = sys.platform == "darwin"


def fake(c):
    """Puts a systemctl and a launchctl first on PATH that do nothing but write their arguments down."""
    bin = c.home + "/bin"
    os.makedirs(bin, exist_ok=True)
    for name in ("systemctl", "launchctl"):
        write(bin + "/" + name, '#!/bin/sh\necho "%s $*" >> "%s/asked"\n' % (name, c.home))
        os.chmod(bin + "/" + name, 0o755)
    c.env["PATH"] = bin + ":" + c.env["PATH"]


def files(c):
    if MAC:
        return [c.home + "/Library/LaunchAgents/org.tunaverse.chai.plist"]
    return [c.home + "/.config/systemd/user/chai-check." + kind for kind in ("service", "timer")]


def the_job(c):
    """The command and the environment that the installed file gives the service manager."""
    if MAC:
        with open(files(c)[0], "rb") as f:
            plist = plistlib.load(f)
        assert plist["RunAtLoad"] and plist["StartInterval"] == 30 and plist["AbandonProcessGroup"], plist
        return plist["ProgramArguments"], plist["EnvironmentVariables"]
    lines = read(files(c)[0]).splitlines()
    assert "Type=oneshot" in lines and "KillMode=process" in lines, lines
    command = shlex.split([l for l in lines if l.startswith("ExecStart=")][0].split("=", 1)[1])
    environment = dict(shlex.split(l.split("=", 1)[1])[0].split("=", 1) for l in lines if l.startswith("Environment="))
    timer = read(files(c)[1])
    assert "OnActiveSec=0" in timer and "OnUnitActiveSec=30" in timer and "WantedBy=timers.target" in timer, timer
    return command, environment


def check(c):
    r = c.command("service", "check", timeout=200)
    assert r.returncode == 0, r
    return r.stdout


def installed_and_removed():
    c = Chai("installed")
    fake(c)
    r = c.command("service", "install", timeout=120)
    assert r.returncode == 0 and all(f in r.stdout for f in files(c)), r
    asked = read(c.home + "/asked")
    assert ("launchctl bootstrap" if MAC else "systemctl --user enable chai-check.timer") in asked, asked
    pid = c.holder()
    assert pid, "install started no Chai"
    command, environment = the_job(c)
    assert command == [BIN, "service", "check"], command
    assert environment["XDG_DATA_HOME"] == c.home + "/.local/share" and environment["CHAI_STORE"] == STORE, environment
    if not MAC and shutil.which("systemd-analyze"):
        r = subprocess.run(
            ["systemd-analyze", "verify", "--user", *files(c)],
            capture_output=True,
            text=True,
            env=dict(os.environ, SYSTEMD_UNIT_PATH=os.path.dirname(files(c)[0]) + ":"),
        )
        assert "chai-check" not in r.stderr, r.stderr
    # What the manager runs, with what it gives: it leaves a Chai that answers, and starts one when none runs.
    job = lambda: subprocess.run(
        command,
        env=dict(environment, HOME=c.home),
        capture_output=True,
        text=True,
        timeout=200,
        stdin=subprocess.DEVNULL,
    )
    r = job()
    assert r.returncode == 0 and c.holder() == pid, r
    c.end()
    r = job()
    assert r.returncode == 0 and c.holder(), r
    pid = c.holder()
    r = c.command("service", "remove")
    assert r.returncode == 0 and not any(os.path.exists(f) for f in files(c)), r
    assert not os.path.exists(c.data + "/unanswered")
    asked = read(c.home + "/asked")
    assert ("launchctl bootout" if MAC else "systemctl --user disable --now chai-check.timer") in asked, asked
    k = c.connect()
    k.ask("hello")
    assert c.holder() == pid, "remove ended Chai"


def a_frozen_chai_is_ended():
    c = Chai("frozen")
    c.lib("bad", BAD % KINDS["loops"])
    c.configure("(import (bad))\n")
    c.start()
    k = c.connect()
    begin(c, k, "victim", script("x", [tool("bash", command="echo trigger")]))
    k.until(lambda: k.notices)
    k.close()
    pid = c.p.pid
    os.kill(pid, signal.SIGSTOP)
    for i in range(4):
        assert "was ended" not in check(c)
        assert c.p.poll() is None, "ended after %d checks" % (i + 1)
    # One answer, and the count begins again.
    os.kill(pid, signal.SIGCONT)
    check(c)
    assert not os.path.exists(c.data + "/unanswered")
    os.kill(pid, signal.SIGSTOP)
    began = time.time()
    for i in range(4):
        check(c)
    assert c.p.poll() is None
    said = check(c)
    c.p.wait(5)
    assert c.p.returncode == -signal.SIGKILL, c.p.returncode
    expected = (
        "Chai did not answer 5 checks in a row, and was ended; at work was the plugin (bad) on the call victim 5.1"
    )
    assert expected in said, said
    if not MAC:
        assert expected in read(c.data + "/log"), read(c.data + "/log")
    print("   ended after %.0f s of checks" % (time.time() - began))


def a_slow_chai_is_left():
    c = Chai("slow")
    c.lib(
        "slow",
        """#!chai
(plugin slow)
(import (chai) (sessions) (hooks))
(define %once? #t)
(define (%now) (time-second (current-time 'time-monotonic)))
(hooks:add! sessions:changed
  (lambda (s)
    (when (and %once? (pair? (sessions:items s)))
      (set! %once? #f)
      (let ([end (+ (%now) 12)]) (let loop () (when (< (%now) end) (loop)))))))
""",
    )
    c.configure("(import (slow))\n")
    c.start()
    k = c.connect()
    begin(c, k, "a", "hello")
    time.sleep(1)
    began = time.time()
    assert check(c) == ""
    assert time.time() - began > 5, "it was not slow"
    assert c.p.poll() is None and not os.path.exists(c.data + "/unanswered")


def a_restarting_chai_is_left():
    c = Chai("restarting")
    c.configure("(options:set! stand-in:pause 0.05)\n")
    c.start()
    k = c.connect()
    begin(c, k, "a", script(" ".join("w%d" % i for i in range(200))))
    k.until(lambda: "w5 " in k.live.get("a", (0, ""))[1])
    pid = c.p.pid
    k.ask("restart")
    said = []
    began = time.time()
    while time.time() - began < 15:
        said.append(check(c))
    assert "".join(said) == "" and c.holder() == pid and c.p.poll() is None, (said, c.holder(), pid)
    assert not os.path.exists(c.data + "/unanswered")
    print("   %d checks across a restart" % len(said))


def real():
    """The machine's own service manager, with the runner's home."""
    home = os.environ["HOME"]
    env = dict(os.environ, CHAI_STORE=STORE)
    config = home + "/.config/chai"
    os.makedirs(config + "/lib", exist_ok=True)
    assert not os.path.exists(config + "/init.ss"), "this home has a Chai of its own"
    for name in ("stand-in.sls", "tasks.sls"):
        shutil.copy(TESTS + "/" + name, config + "/lib/")
    write(config + "/init.ss", INIT)
    chai = lambda *a: subprocess.run(
        [BIN, *a], env=env, capture_output=True, text=True, timeout=900, stdin=subprocess.DEVNULL
    )
    c = Chai("real", install=False)
    c.data = home + "/.local/share/chai"
    for arguments in (("--install",), ("service", "install")):
        r = chai(*arguments)
        print(r.stdout, r.stderr)
        assert r.returncode == 0, arguments

    def serving():
        listed = subprocess.run(["ps", "-ax", "-o", "pid=,command="], capture_output=True, text=True).stdout
        return [int(l.split()[0]) for l in listed.splitlines() if l.split(None, 1)[1:] == [BIN + " serve"]]

    # Seen by ps and not by connecting, as a Chai that is stopped queues each connection, and macOS holds only 128.
    def comes_back(old, wait):
        began = time.time()
        while old in serving() or not serving():
            assert time.time() - began < wait, "no Chai came back: " + read(c.data + "/log")[-3000:]
            time.sleep(1)
        print("   back after %.0f s" % (time.time() - began))
        while c.holder() in (None, old):
            assert time.time() - began < wait + 120, "it does not listen: " + read(c.data + "/log")[-3000:]
            time.sleep(2)
        return c.holder()

    pid = c.holder()
    os.kill(pid, signal.SIGKILL)
    pid = comes_back(pid, 90)
    os.kill(pid, signal.SIGSTOP)
    pid = comes_back(pid, 420)
    r = chai("service", "remove")
    assert r.returncode == 0, r
    time.sleep(40)
    assert c.holder() == pid, "remove ended Chai"
    os.kill(pid, signal.SIGKILL)
    time.sleep(45)
    assert c.holder() is None, "something starts it still"
    assert not any(os.path.exists(f.replace(c.home, home)) for f in files(c))


def a_chai_that_refuses_is_left():
    c = Chai("refuses")
    c.start()
    c.connect().ask("hello")
    c.kill()
    db = sqlite3.connect(c.data + "/sessions.db")
    db.execute("PRAGMA user_version = 9")
    db.close()
    said = check(c)
    assert "left alone" in said and "newer Chai" in said, said
    before = os.path.getsize(c.data + "/log")
    for i in range(3):
        assert check(c) == "", "said again"
    assert os.path.getsize(c.data + "/log") == before and c.holder() is None, "it was started again"
    # By hand it is tried again.
    r = c.command("start", timeout=200)
    assert r.returncode == 1 and "newer Chai" in r.stderr, r


CASES = [
    installed_and_removed,
    a_frozen_chai_is_ended,
    a_slow_chai_is_left,
    a_restarting_chai_is_left,
    a_chai_that_refuses_is_left,
]

if __name__ == "__main__":
    if sys.argv[1:] == ["real"]:
        real()
    else:
        run(CASES)
