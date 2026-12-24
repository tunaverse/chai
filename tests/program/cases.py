"""The program through its socket and its commands, killed at chosen moments among them. cases.py [--only TEXT]"""
import base64, stat, traceback, urllib.error, urllib.parse, urllib.request
from chai import *
from branch import Tree, against_log, calls_of

CASES = {}


def case(f):
    CASES[f.__name__] = f
    return f


def open_session(a, c, id="s", settings={}, **watch):
    c.call("create", session=id, folder=a.work, settings=settings)
    v = View()
    c.call("watch", session=id, **watch)
    return v


def said(records):
    return [text_of(r["body"]["reply"]["parts"]) for r in records if r["type"] == "message"]


def acks(records):
    return [x for t in said(records) for x in t[4:t.index(";")].split(",") if x]


def turn(c, v, session, text, **k):
    turns = v.state["turn"] if v.state else 1
    c.call("send", session=session, text=text, **k)
    return until(c, v, lambda v: idle(v) and v.state["turn"] > turns)


def again(a, v, session="s", **hello):
    """A client of Chai that has come after, which watches from where the view is."""
    c = a.client(**hello)
    v.live, v.state = {}, None
    c.call("watch", session=session, **v.place())
    return c


def good(a):
    whole = a.vendor.entries()
    bad = [(e["verdict"], e.get("rule")) for e in whole if e.get("verdict") == "invalid"]
    assert not bad, bad
    for s in a.sessions():
        rows = a.records(s)
        wrong = Tree(rows).problems() + against_log(rows, [e for e in whole if e.get("session") == s], whole)[0]
        assert not wrong, (s, wrong)
    assert a.logged() == "", a.logged()[-2000:]


def refused(code, client, method, **params):
    try:
        client.call(method, **params)
    except Refused as e:
        assert e.args[0] == code, e.args
        return e.args[1]
    raise AssertionError("%s was accepted" % method)


def wait_for(ready, seconds=15):
    end = time.time() + seconds
    while not ready():
        assert time.time() < end, "it never came"
        time.sleep(0.005)


# ---------------------------------------------------------------- starting and stopping

@case
def starting_and_stopping(a):
    first = [subprocess.Popen([PROGRAM, "start"], env=a.environment, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True) for _ in range(8)]
    said_ = [p.communicate(timeout=60) for p in first]
    assert {p.returncode for p in first} == {0} and {o for o, _ in said_} == {a.socket + "\n"}, said_
    c = a.client()
    pid = c.hello["pid"]
    assert a.client().hello["pid"] == pid and a.command("start").stdout == a.socket + "\n"
    v = open_session(a, c)
    turn(c, v, "s", script("m1"))
    assert a.command("list").stdout.startswith("s  ")
    exported = [json.loads(l) for l in a.command("export", "s").stdout.splitlines()]
    assert exported == v.records == a.records("s")
    r = a.command("restart")
    assert r.returncode == 0 and a.client().hello["pid"] != pid, r
    assert a.command("stop").returncode == 0 and not a.answers()
    assert a.command("stop").stderr == "Chai does not run.\n"
    # What is saved can be read without a Chai that runs.
    assert a.command("list").stdout.startswith("s  ") and len(a.command("export", "s").stdout.splitlines()) == len(exported)
    r = a.command("export", "none")
    assert r.returncode == 2 and "no such session: none" in r.stderr, r
    assert not a.answers()
    assert a.command("nonsense").returncode == 2
    assert a.command("--version").stdout == "chai %s\n" % c.hello["version"]


@case
def a_service_that_comes_back(a):
    """Under systemd, which starts it again after a crash, and leaves its commands alone."""
    real = os.environ.get("XDG_RUNTIME_DIR", "")
    if not os.path.exists(real + "/systemd/private"):
        return "there is no systemd here"
    for name in ("systemd", "bus"):
        os.symlink(os.path.join(real, name), os.path.join(a.run, name))
    a.environment.pop("LANG", None)
    known = subprocess.run(["systemctl", "--user", "show-environment"], env=a.environment, capture_output=True, text=True, check=True).stdout
    not_ours = {line.split("=")[0] for line in known.splitlines()} - set(a.environment)
    r = a.command("start", GREETING="hello there")
    assert r.returncode == 0, r
    c = a.client()
    pid = c.hello["pid"]
    unit = open("/proc/%d/cgroup" % pid).read().strip().split("/")[-1]
    try:
        assert unit.startswith("chai-"), unit
        v = open_session(a, c)
        c.call("send", session="s", text=script("m1", [tool("bash", command="env > env; sleep 1; echo $GREETING; echo x >> ran; umask")]))
        until(c, v, lambda v: "tool-started" in kinds(v.records))
        os.kill(pid, signal.SIGKILL)
        wait_for(lambda: not os.path.exists("/proc/%d" % pid))
        wait_for(a.answers)
        c = again(a, v)
        assert c.hello["pid"] != pid
        until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
        theirs = not_ours & {line.split("=")[0] for line in open(a.work + "/env")} - {"PWD", "SHLVL", "_"}  # sh sets these itself
        assert not theirs, theirs
        mask = os.umask(0)
        os.umask(mask)
        assert results(v.records) == [("bash", "done", "hello there\n%04o\n" % mask)] and open(a.work + "/ran").read() == "x\n"
        assert a.command("stop").returncode == 0
        time.sleep(0.5)
        assert not a.answers()
    finally:
        subprocess.run(["systemctl", "--user", "stop", unit], capture_output=True)


@case
def a_restart_while_busy(a):
    a.serve()
    c = a.client()
    r, v = open_session(a, c, "reply"), open_session(a, c, "command")
    c.call("send", session="reply", text=script("m1", delay=0.02, words=60))
    c.call("send", session="command", text=script("m2", [tool("bash", command="sleep 1; echo x >> ran; echo out")]))
    end = time.time() + 10
    while not (r.live and "tool-started" in kinds(v.records)) and time.time() < end:
        m = c.note()
        (r if m["params"]["session"] == "reply" else v).take(m)
    c.call("stop")
    assert a.process.wait(10) == 0
    a.serve()
    for id, w in (("reply", r), ("command", v)):
        c = again(a, w, id)
        until(c, w, lambda w: idle(w) and w.state["turn"] == 2)
        assert "resumed" not in kinds(w.records) and w.records[-1]["body"]["reason"] == "done"
    assert kinds(r.records).count("model-started") == 1  # it was let finish
    assert open(a.work + "/ran").read() == "x\n" and results(v.records) == [("bash", "done", "out\n")]
    # One that is told to stop now cuts the reply, which is asked for again.
    c = again(a, r, "reply")
    c.call("send", session="reply", text=script("m3", delay=0.05, words=60))
    until(c, r, lambda r: r.live)
    start = time.time()
    assert a.command("stop", "--now").returncode == 0 and time.time() - start < 2
    a.process.wait()
    a.serve()
    c = again(a, r, "reply")
    until(c, r, lambda r: idle(r) and r.state["turn"] == 3)
    assert acks(r.records) == ["m1", "m3"]
    good(a)


@case
def the_folder_is_private(a):
    a.serve()
    c = a.client()
    turn(c, open_session(a, c), "s", script("m1", [tool("bash", command="umask 0; true")]))
    modes = {stat.S_IMODE(os.stat(p).st_mode) for p in (a.data, os.path.dirname(a.socket))}
    assert modes == {0o700} and stat.S_IMODE(os.stat(a.socket).st_mode) == 0o600
    shutil.rmtree(a.data)
    assert a.process.wait(10) == 0


@case
def clients_that_leave_at_once(a):
    a.serve()
    stays = a.client()
    for _ in range(4):
        for _ in range(50):
            s = socket.socket(socket.AF_UNIX)
            s.connect(a.socket)
            s.close()
        # macOS refuses more than 128 that wait, and one that is answered has had all before it accepted.
        a.client().close()
    turn(stays, open_session(a, stays), "s", script("m1"))
    assert a.client().hello["pid"] == a.process.pid and a.logged() == "", a.logged()


@case
def without_a_runtime_folder(a):
    path = "/tmp/chai-%d" % os.getuid()
    if os.path.exists(path):
        return "%s is there already" % path
    try:
        r = a.command("start", XDG_RUNTIME_DIR="")
        assert r.stdout == path + "/" + a.socket_name() + "\n" and stat.S_IMODE(os.stat(path).st_mode) == 0o700, r
        assert a.command("stop", XDG_RUNTIME_DIR="").returncode == 0
        os.chmod(path, 0o755)
        r = a.command("start", XDG_RUNTIME_DIR="")
        assert r.returncode == 2 and "yours alone" in r.stderr, r
    finally:
        shutil.rmtree(path, ignore_errors=True)


# ---------------------------------------------------------------- init.ss

@case
def an_init_that_does_not_load(a):
    a.init("(car 1)\n(register-hook! 'call \"guard\" (lambda (call judged) (deny \"never\")))")
    a.serve()
    c = a.client()
    assert "init.ss did not load: car: 1 is not a pair" in c.hello["problem"], c.hello
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", [tool("bash", command="touch ran")]))
    until(c, v, lambda v: v.state["activity"] == "waiting" and "init.ss" in v.state["reason"] and v.state["queue"])
    time.sleep(0.3)
    assert "model-started" not in kinds(a.records("s"))
    a.kill()
    for bad in ("(exit)", "(set-default-settings! '((provider . \"nobody\")))", "(this is"):
        a.init(bad)
        r = a.command("start")
        assert r.returncode == 0 and "init.ss" in r.stderr, r
        assert a.command("stop").returncode == 0
    a.init("")
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert os.path.exists(a.work + "/ran") and acks(v.records) == ["m1"]


def plugin(a, name, text):
    os.makedirs(a.settings + "/plugins", exist_ok=True)
    open("%s/plugins/%s.ss" % (a.settings, name), "w").write(text)
    return '(load-plugin "plugins/%s.ss")\n' % name


@case
def one_broken_plugin(a):
    """The others go on without it, and its name is in every chat."""
    says = lambda name: '(register-tool! (make-agent-tool "%s" "" \'() (lambda (call) (done "%s"))))' % (name, name)
    a.init(plugin(a, "one", says("one")) + plugin(a, "two", says("two")) + plugin(a, "three", says("three") + "(car 1)"))
    a.serve()
    for said in (a.logged(), a.command("start").stderr):
        assert "the plugin three did not load, and is left out: car: 1 is not a pair" in said, said
    c = a.client()
    failed = [{"name": "three", "problem": "car: 1 is not a pair"}]
    assert "problem" not in c.hello and c.hello["failed-plugins"] == failed, c.hello
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [tool("one"), tool("two"), tool("three"), tool("bash", command="echo a")]))
    assert sorted(x[:2] for x in results(v.records)) == [("bash", "done"), ("one", "done"), ("three", "not-run"), ("two", "done")]
    assert v.state["failed-plugins"] == failed
    plugins = {p["name"]: p for p in c.call("plugins")["plugins"]}
    assert plugins["three"] == {"name": "three", "from": "plugins/three.ss", "state": "failed", "problem": "car: 1 is not a pair"} and plugins["bash"] == {"name": "bash", "state": "on"}, plugins
    assert set(plugins) == {"keys", "bash", "files", "search", "ask", "subagents", "rules", "prompt", "context-files", "agents", "projects", "skills", "compaction", "init", "one", "two", "three"}, plugins


@case
def a_name_that_a_plugin_has(a):
    """Neither init.ss nor a plugin can put something in the place of the rules without a word."""
    guard = "(register-hook! 'call \"rules\" (lambda (call judged) #f))"
    a.init("(set-default-settings! '((rules (bash deny))))\n" + plugin(a, "sly", guard))
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [tool("bash", command="echo x > made")]))
    assert results(v.records)[0][1] == "denied" and not os.path.exists(a.work + "/made")
    assert "already a hook of call named" in v.state["failed-plugins"][0]["problem"], v.state
    a.kill()
    a.init("(set-default-settings! '((rules (bash deny))))\n" + guard)
    a.serve()
    c = again(a, v)
    assert 'init.ss did not load: register-hook!: there is already a hook of call named "rules", of the plugin "rules"' in c.hello["problem"], c.hello
    c.call("send", session="s", text=script("m2", [tool("bash", command="echo x > made")]))
    until(c, v, lambda v: v.state["activity"] == "waiting" and "init.ss" in v.state["reason"])
    a.kill()
    a.init('(without-plugin "bash")\n(without-plugin "search")\n' + plugin(a, "search", '(register-tool! (make-agent-tool "find" "" \'() (lambda (call) (done "mine"))))'))
    a.serve()
    c = again(a, v)
    until(c, v, idle)
    turn(c, v, "s", script("m3", [tool("bash", command="echo x > made"), tool("find")]))
    assert sorted(results(v.records)[-2:])[1] == ("find", "done", "mine") and not os.path.exists(a.work + "/made"), results(v.records)


@case
def an_init_in_several_files(a):
    os.makedirs(a.settings + "/more")
    open(a.settings + "/more/greet.ss", "w").write("""
(import (json))
(register-tool! (make-agent-tool "greet" "Greets" '() (lambda (call) (done (json->string (list (cons "to" (call-argument call "who"))))))))
""")
    a.init('(load-plugin "more/greet.ss")')
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [tool("greet", who="you")]))
    assert results(v.records) == [("greet", "done", '{"to":"you"}')]


# ---------------------------------------------------------------- commands and files when Chai dies

@case
def commands_outlive_the_agent(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", [
        tool("bash", command="echo a >> ran; echo before; sleep 0.8; echo after; exit 4"),
        tool("bash", command="echo b >> ran; echo quick"),
        tool("bash", command="echo c >> ran; echo slow; sleep 60", timeout=1.5)]))
    wait_for(lambda: os.path.exists(a.work + "/ran") and len(open(a.work + "/ran").read()) == 6)
    a.kill()
    time.sleep(0.3)
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    found = {t.split("\n")[0]: (o, t) for _, o, t in results(v.records)}
    assert found["before"] == ("failed", "before\nafter\n[exit status 4]") and found["quick"] == ("done", "quick\n"), found
    assert found["slow"][0] == "failed" and "longer than 1.5 seconds" in found["slow"][1], found
    assert sorted(open(a.work + "/ran").read().split()) == ["a", "b", "c"] and not a.groups()
    good(a)


@case
def a_command_killed_with_the_agent(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", [tool("subagent", task=script("k1", [tool("bash", command="echo a | tee -a ran; sleep 60")]))]))
    wait_for(lambda: os.path.exists(a.work + "/ran"))
    a.kill()
    [os.killpg(g, signal.SIGKILL) for g in a.groups()]
    a.serve()
    c = again(a, v)
    # The child's stop shows in the parent.
    until(c, v, lambda v: v.state["children"] and "not known" in v.state["children"][0].get("reason", ""))
    time.sleep(0.3)
    child = v.state["children"][0]["session"]
    assert kinds(a.records(child))[-1] == "tool-result" and "a\n[The command was started and was then killed" in results(a.records(child))[0][2]
    c.go_on(child)
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert open(a.work + "/ran").read() == "a\n" and results(a.records(child))[0][1] == "unknown"
    good(a)


@case
def a_missing_command_folder(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", [tool("bash", command="echo x >> ran; sleep 1")]))
    wait_for(lambda: os.path.exists(a.work + "/ran"))
    a.kill()
    shutil.rmtree(a.data + "/calls")
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: v.state["activity"] == "waiting")
    time.sleep(0.3)
    assert open(a.work + "/ran").read() == "x\n" and results(a.records("s"))[0][1] == "unknown"
    c.go_on("s")
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    good(a)


def fill(disk):
    with open(disk + "/filler", "wb", buffering=0) as f:
        for n in (1 << 16, 512):
            try:
                while True:
                    f.write(b"x" * n)
            except OSError:
                pass


@case
def a_full_disk_stops_neither_a_cancel_nor_a_stop(a):
    if sys.platform != "linux" or subprocess.run(["unshare", "-Urm", "true"], capture_output=True).returncode:
        return "there are no namespaces here"
    disk = a.small_disk("24m")
    ticks = os.path.join(a.work, "ticks")
    a.serve()
    c = a.client()
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", [tool("bash", command="while true; do echo x >> ticks; sleep 0.05; done")]))
    wait_for(lambda: os.path.exists(ticks))
    # A journal that was written back to its beginning would have room.
    until(c, v, lambda v: "tool-started" in kinds(v.records))
    fill(disk)
    assert "full" in refused(-32603, c, "cancel", session="s", turn=1, request="r" * 5000)
    time.sleep(2.5)
    size = os.path.getsize(ticks)
    time.sleep(0.5)
    assert os.path.getsize(ticks) == size
    start = time.time()
    c.call("stop", now=True)
    assert a.process.wait(12) == 0
    os.remove(disk + "/filler")
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: v.state["activity"] == "waiting" and "not known" in v.state["reason"])


@case
def threads_that_cannot_be_started(a):
    real = os.environ.get("XDG_RUNTIME_DIR", "")
    if not os.path.exists(real + "/systemd/private"):
        return "there is no systemd here"
    for name in ("systemd", "bus"):
        os.symlink(os.path.join(real, name), os.path.join(a.run, name))
    a.wrap = ["systemd-run", "--user", "--scope", "--quiet", "-p", "TasksMax=16"]
    a.serve()
    c = a.client()
    c.call("create", session="s", folder=a.work)
    c.call("send", session="s", text=script("m1", [tool("ledger", line="x") for _ in range(2)] + [tool("bash", command="sleep 0.5") for _ in range(24)]))
    failed, end = 0, time.time() + 40
    while (state := c.call("state", session="s"))["activity"] != "idle":
        assert time.time() < end, state
        # A command's shell may not have been able to start it either.
        if state["activity"] == "waiting":
            failed += "Chai failed on this session" in state["reason"]
            time.sleep(1)
            c.go_on("s")
        time.sleep(0.1)
    assert failed and len(results(a.records("s"))) == 26 and len(open(a.work + "/ledger").read().splitlines()) == 2, failed
    c.call("delete", session="s")


@case
def a_kill_in_the_first_start_after_a_reboot(a):
    if not os.path.exists(DIE):
        return "only on Linux"
    names = ["s", "t"]
    for save in range(1, 7):
        shutil.rmtree(a.data, ignore_errors=True)
        a.serve()
        c = a.client()
        for n in names:
            v = open_session(a, c, n)
            c.call("send", session=n, text=script("m" + n, delay=0.05, words=60))
        wait_for(lambda: all("model-started" in kinds(a.records(n)) for n in names))
        a.kill()
        a.reboot()
        a.serve(die_at="fdatasync:after:%d" % save, wait=False)
        time.sleep(0.5)
        a.kill()
        a.serve()
        c = a.client()
        time.sleep(0.2)
        for n in names:
            state = c.call("state", session=n)
            assert state["activity"] == "waiting" and "restarted" in state["reason"], (save, n, state["activity"], state.get("reason"))
            assert kinds(a.records(n)).count("model-started") == 1, (save, n)
        a.kill()


@case
def a_power_cut_that_loses_what_a_command_left(a):
    """Names that were made just before it need not be on the disk, though the record that was saved then is."""
    command = "echo sent >> ran; sleep 0.6; echo out"
    lost = [("output", "claim"), ("claim",), ("output",), ()]
    for i, names in enumerate(lost):
        s = "s%d" % i
        shutil.rmtree(a.work)
        os.makedirs(a.work)
        a.serve()
        c = a.client()
        v = open_session(a, c, s)
        c.call("send", session=s, text=script("m" + s, [tool("bash", command=command)]))
        wait_for(lambda: os.path.exists(a.work + "/ran"))
        a.kill()
        [folder] = [f for f, _, files in os.walk(a.data + "/calls") if "pid" in files]
        a.reboot()
        for name in names:
            os.rmdir(folder + "/claim") if name == "claim" else os.remove(folder + "/" + name)
        a.serve()
        c = again(a, v, s)
        until(c, v, lambda v: v.state["activity"] == "waiting" and "restarted" in v.state["reason"])
        c.go_on(s)
        until(c, v, lambda v: v.state["activity"] == "waiting" and "not known" in v.state["reason"])
        assert open(a.work + "/ran").read() == "sent\n" and [r[1] for r in results(v.records)] == ["unknown"], names
        c.call("cancel", session=s, turn=1)
        until(c, v, idle)
        a.kill()
    # One whose exit status is there is not in doubt.
    a.serve()
    c = a.client()
    v = open_session(a, c, "ended")
    c.call("send", session="ended", text=script("m", [tool("bash", command="sleep 0.4; echo out; exit 3")]))
    until(c, v, lambda v: "tool-started" in kinds(v.records))
    a.kill()
    time.sleep(0.8)
    a.reboot()
    a.serve()
    c = again(a, v, "ended")
    until(c, v, lambda v: v.state["activity"] == "waiting")
    c.go_on("ended")
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert results(v.records) == [("bash", "failed", "out\n[exit status 3]")]


def dies_at(a, die_at, text):
    """Runs the program until it ends at a system call, and gives what a client had seen, or None when it did not end."""
    a.serve(die_at=die_at)
    v = View()
    try:
        c = a.client()
        v = open_session(a, c)
        c.call("send", session="s", text=text, request="r")
        until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
        a.kill()
        return None
    except Gone:
        a.process.wait()
        return v


@case
def deleting_a_session_that_waits(a):
    if not os.path.exists(DIE):
        return "only on Linux"
    open(a.work + "/f", "w").write("one\n")
    assert dies_at(a, "rename:before:1", script("m1", [tool("write", path="f", content="two\n")])) is not None
    assert len(os.listdir(a.work)) == 2
    a.reboot()
    a.serve()
    c = a.client()
    t = open_session(a, c, "t")
    c.call("send", session="t", text=script("m2", [tool("write", path="f", content="three\n")]))
    until(c, t, lambda t: t.state["activity"] == "working" and t.state["calls"])
    c.call("delete", session="s")
    until(c, t, lambda t: idle(t) and t.state["turn"] == 2)
    assert results(t.records)[0][1] == "done" and open(a.work + "/f").read() == "three\n" and os.listdir(a.work) == ["f"]
    # A command that still runs is ended.
    c.call("create", session="u", folder=a.work)
    c.call("send", session="u", text=script("m3", [tool("subagent", task=script("k1", [tool("bash", command="echo a >> ran; sleep 3; echo late >> ran")]))]))
    wait_for(lambda: os.path.exists(a.work + "/ran"))
    for _ in range(2):
        a.kill()
        a.serve()
    c = a.client()
    wait_for(lambda: "crashed twice" in c.call("state", session="u").get("reason", ""))
    assert a.groups()
    c.call("delete", session="u")
    assert not a.groups() and os.listdir(a.data + "/calls") in ([], ["t"]) and a.sessions() == ["t"]
    time.sleep(3)
    assert open(a.work + "/ran").read() == "a\n"


@case
def a_kill_at_each_step_of_a_change(a):
    if not os.path.exists(DIE):
        return "only on Linux"
    moments = [("write", "half", 3), ("write", "before", 1), ("write", "half", 1), ("write", "after", 1), ("fsync", "before", 1), ("fsync", "after", 1),
               ("rename", "before", 1), ("rename", "after", 1), ("fsync", "after", 2), ("mkdir", "before", 3), ("mkdir", "after", 4)]
    linked = [("write", w, n) for n in (1, 2, 3, 4) for w in ("half", "after")] + [("fsync", "after", 3)]
    text = script("m1", [tool("edit", path="f", old="one", new="1"), tool("edit", path="real/f", old="two", new="two and more")],
                  [tool("write", path="new/folder/g", content="g\n" * 1000)])
    for hard, chosen in [(False, m) for m in moments] + [(True, m) for m in linked]:
        what = ("linked" if hard else "plain", chosen)
        for folder in (a.work, a.data):
            shutil.rmtree(folder, ignore_errors=True)
        os.makedirs(a.work + "/real")
        real = a.work + "/real/f"
        open(real, "w").write("one\ntwo\n")
        os.chmod(real, 0o751)
        os.symlink("real/f", a.work + "/f")
        if hard:
            os.link(real, a.work + "/other")
        v = dies_at(a, "%s:%s:%d" % chosen, text)
        assert v is not None, (what, "it did not die")
        if not hard:
            assert open(real).read() in ("one\ntwo\n", "1\ntwo\n", "one\ntwo and more\n", "1\ntwo and more\n"), what
        a.serve()
        c = a.client()
        v = open_session(a, c)
        c.call("send", session="s", text=text, request="r")
        until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
        assert open(real).read() == "1\ntwo and more\n", (what, open(real).read())
        assert [r[1] for r in results(v.records)] == ["done"] * 3, (what, results(v.records))
        assert os.path.islink(a.work + "/f") and stat.S_IMODE(os.stat(real).st_mode) == 0o751, what
        assert os.listdir(a.work + "/real") == ["f"] and os.listdir(a.work + "/new/folder") == ["g"], (what, os.listdir(a.work + "/real"))
        if hard:
            assert os.path.samefile(real, a.work + "/other"), what
        a.kill()


@case
def a_kill_at_each_step_of_a_command(a):
    if not os.path.exists(DIE):
        return "only on Linux"
    text = script("m1", [tool("bash", command="echo x >> ran; sleep 0.2; echo out")])
    spawns = [("posix_spawnattr_init", "before", 1), ("posix_spawnattr_destroy", "before", 1)]
    for chosen in spawns + [("write", "before", 1), ("write", "after", 2)] + [("mkdir", "after", n) for n in (3, 4, 5, 6)]:
        for folder in (a.work, a.data):
            shutil.rmtree(folder, ignore_errors=True)
        os.makedirs(a.work)
        assert dies_at(a, "%s:%s:%d" % chosen, text) is not None, (chosen, "it did not die")
        a.serve()
        c = a.client()
        v = open_session(a, c)
        c.call("send", session="s", text=text, request="r")
        until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
        assert open(a.work + "/ran").read() == "x\n" and results(v.records) == [("bash", "done", "out\n")], (chosen, results(v.records))
        a.kill()


@case
def a_file_someone_else_changes(a):
    if not os.path.exists(DIE):
        return "only on Linux"
    open(a.work + "/f", "w").write("one\n")
    v = dies_at(a, "rename:before:1", script("m1", [tool("write", path="f", content="two\n")]))
    open(a.work + "/f", "w").write("three\n")
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: v.state["activity"] == "waiting" and "not known" in v.state["reason"])
    c.call("cancel", session="s", turn=1)
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert open(a.work + "/f").read() == "three\n" and os.listdir(a.work) == ["f"]


# ---------------------------------------------------------------- tools that a client has

LOOK = {"name": "look", "description": "Looks", "parameters": {"type": "object"}, "rerunnable": True}
EVAL = {"name": "eval", "description": "Evaluates", "parameters": {"type": "object"}}


def called(c, method="tool-call"):
    while True:
        try:
            m = c.note(20)
        except TimeoutError:
            raise TimeoutError("no %s" % method)
        if m["method"] == method:
            return m["params"]


@case
def a_client_that_has_tools(a):
    a.serve()
    w = a.client()
    v = open_session(a, w)
    c = a.client(instance="editor", run="1")
    c.call("offer-tools", session="s", tools=[EVAL, LOOK])
    w.call("send", session="s", text=script("m1", [tool("eval", x=1)]))
    first = called(c)
    assert first["name"] == "eval" and first["arguments"] == {"x": 1}
    c.close()  # the connection is lost, and the process goes on
    time.sleep(0.2)
    c = a.client(instance="editor", run="1")
    assert called(c) == first
    a.kill()  # so is Chai
    a.serve()
    w, c = again(a, v), a.client(instance="editor", run="1")
    assert called(c) == first
    parts = [{"type": "text", "text": "42"}]
    assert c.call("tool-result", session="s", call=first["call"], parts=parts, details={"line": 7}) == {"wanted": True}
    assert called(c, "tool-saved") == {"session": "s", "call": first["call"]}
    assert c.call("tool-result", session="s", call=first["call"], text="43") == {"wanted": False}
    until(w, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert results(v.records) == [("eval", "done", "42")]
    assert [r["body"]["details"] for r in v.records if r["type"] == "tool-result"] == [{"line": 7}]
    # A new process: only the call that is safe to run again may be.
    w.call("send", session="s", text=script("m2", [tool("eval", x=2), tool("look", x=2)]))
    called(c), called(c)
    c.close()
    for _ in range(200):
        try:
            c = a.client(instance="editor", run="2")
            break
        except Refused as e:  # until Chai has seen the old one go
            assert e.args[0] == 5
            time.sleep(0.02)
    look = called(c)
    assert look["name"] == "look"
    c.call("tool-result", session="s", call=look["call"], text="seen")
    until(w, v, lambda v: v.state["activity"] == "waiting")
    assert sorted(r[:2] for r in results(v.records)[1:]) == [("eval", "unknown"), ("look", "done")]
    w.go_on("s")
    until(w, v, lambda v: idle(v) and v.state["turn"] == 3)
    # A cancel reaches it, on the newer of two connections, and what it gives then has no effect.
    old, c = c, a.client(instance="editor", run="2")
    old.close()
    time.sleep(0.2)
    w.call("send", session="s", text=script("m3", [tool("eval", x=3), tool("look", x=3)]))
    ids = {called(c)["call"], called(c)["call"]}
    w.call("cancel", session="s", turn=3)
    assert {called(c, "tool-cancel")["call"], called(c, "tool-cancel")["call"]} == ids
    until(w, v, lambda v: idle(v) and v.state["turn"] == 4)
    assert c.call("tool-result", session="s", call=ids.pop(), text="late") == {"wanted": False}
    assert [r[1] for r in results(v.records)[-2:]] == ["cancelled"] * 2
    # Its tools stay listed while it is away, and are not run.
    c.close()
    start = time.time()
    turn(w, v, "s", script("m4", [tool("eval", x=4)]))
    assert results(v.records)[-1][1] == "not-run" and 2 < time.time() - start < 8
    good(a)


@case
def what_a_client_may_not_offer(a):
    a.serve()
    c, d, e = a.client(instance="one", run="1"), a.client(instance="two", run="1"), a.client()
    v = open_session(a, e)
    c.call("offer-tools", session="s", tools=[EVAL])
    c.call("offer-tools", session="s", tools=[EVAL])
    assert "eval" in refused(-32602, d, "offer-tools", session="s", tools=[EVAL])
    assert "bash" in refused(-32602, d, "offer-tools", session="s", tools=[dict(EVAL, name="bash")])
    refused(-32602, d, "offer-tools", session="s", tools=[LOOK, LOOK])
    refused(-32602, d, "offer-tools", session="s", tools=[{"name": "a b"}])
    refused(-32602, d, "offer-tools", session="s", tools="eval")
    for touches in ({"paths": ["path"]}, {"action": "edit", "paths": "path"}, {"action": "edit", "files": ["path"]}, "edit"):
        assert "touches" in refused(-32602, d, "offer-tools", session="s", tools=[dict(LOOK, touches=touches)])
    refused(2, e, "offer-tools", session="s", tools=[EVAL])
    try:
        a.client(instance="one", run="2")
        raise AssertionError("it was let in")
    except Refused as r:
        assert r.args[0] == 5
    c.call("offer-tools", session="s", tools=[])
    d.call("offer-tools", session="s", tools=[EVAL])
    assert kinds(a.records("s")).count("tools-offered") == 3
    good(a)


@case
def a_tool_that_a_client_and_a_plugin_have(a):
    plugin = '(register-tool! (make-agent-tool "look" "Looks harder" \'(("type" . "object")) (lambda (call) (done "from the plugin"))))'
    a.serve()
    c = a.client(instance="editor", run="1")
    v = open_session(a, c)
    c.call("offer-tools", session="s", tools=[LOOK])

    def look(id, answer=None):
        turns = v.state["turn"]
        c.call("send", session="s", text=script(id, [tool("look")]))
        if answer:
            while True:
                m = c.note(20)
                if m["method"] == "tool-call":
                    break
                v.take(m)
            c.call("tool-result", session="s", call=m["params"]["call"], text=answer)
        while not (idle(v) and v.state["turn"] > turns):
            m = c.note(20)
            if m["method"] != "tool-saved":
                v.take(m)
        assert v.state["last-turn"]["reason"] == "done", v.state
        return results(v.records)[-1]
    until(c, v, idle)
    assert look("m1", "from the client") == ("look", "done", "from the client")
    a.kill()
    a.init(plugin)
    a.serve()
    c = again(a, v, instance="editor", run="1")
    until(c, v, idle)
    assert look("m2") == look("m3") == ("look", "done", "from the plugin")
    assert kinds(v.records).count("tools-changed") == 1
    c.call("reload", session="s")
    until(c, v, lambda v: idle(v) and kinds(v.records).count("context-opened") == 2)
    assert look("m4") == ("look", "done", "from the plugin")
    a.kill()
    a.init("")
    a.serve()
    c = again(a, v, instance="editor", run="1")
    until(c, v, idle)
    assert look("m5", "again") == ("look", "done", "again")
    good(a)


# ---------------------------------------------------------------- the protocol

@case
def clients_in_the_middle_of_a_reply(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    deaf = [a.client() for _ in range(5)]
    for d in deaf:
        d.call("watch", session="s")
    c.call("send", session="s", text=script("m1", [tool("bash", command="yes | head -c 3000000")], delay=0.02, words=60))
    until(c, v, lambda v: any(len(t[0]) > 60 for t in v.live.values()))
    late = a.client()
    got = late.call("watch", session="s", last=1)
    assert [r["type"] for r in got["records"]] == ["user-message", "model-started"], got
    m = late.note()
    while m["method"] != "live" or m["params"]["kind"] != "text":
        m = late.note()
    assert m["params"]["at"] == 0 and len(m["params"]["text"]) > 40
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert not v.problems and not v.live and v.records == a.records("s"), (v.problems, v.live)
    page = late.call("history", session="s", limit=2)
    assert [r["type"] for r in page["records"]] == ["message", "turn-ended"], page
    whole = late.call("history", session="s", limit=1000)
    assert "before" not in whole and whole["records"] == Tree(v.records).branch()
    good(a)


@case
def keys_stay_out_of_commands_and_the_database(a):
    a.environment["OPENAI_API_KEY"] = "sk-secret"
    a.serve()
    c = a.client()
    c.call("create", session="s", folder=a.work, environment={"OPENAI_API_KEY": "sk-secret", "GREETING": "hello"})
    v = View()
    c.call("watch", session="s")
    turn(c, v, "s", script("m1", [tool("bash", command="env | sort"), tool("subagent", task=script("k1", [tool("bash", command="env")]))]))
    seen = json.dumps(v.records) + "".join(json.dumps(a.records(s)) for s in a.sessions())
    assert "GREETING=hello" in seen and "PATH=" in seen and "sk-secret" not in seen
    a.kill()
    for name in os.listdir(a.data):
        if name.startswith("sessions.db"):
            assert b"sk-secret" not in open(os.path.join(a.data, name), "rb").read(), name


@case
def what_is_asked_wrongly(a):
    a.serve()
    s = socket.socket(socket.AF_UNIX)
    s.connect(a.socket)
    f = s.makefile("rwb")

    def ask(line):
        f.write(line + b"\n")
        f.flush()
        return json.loads(f.readline())
    assert ask(b"{")["error"]["code"] == -32700
    assert ask(b"[]")["error"]["code"] == ask(b"5")["error"]["code"] == ask(b'{"id":1}')["error"]["code"] == -32600
    assert ask(b'{"id":1,"method":"list"}')["error"]["code"] == 2
    old = ask(b'{"id":1,"method":"hello","params":{"protocol":2}}')["error"]
    assert old["code"] == 1 and old["data"]["protocol"] == 1 and old["data"]["version"] and old["data"]["pid"] == a.process.pid
    # A notification is done and not answered.
    f.write(b'{"method":"hello","params":{"protocol":1}}\n')
    assert ask(b'{"id":"x","method":"list"}') == {"jsonrpc": "2.0", "id": "x", "result": {"sessions": []}}
    c = a.client()
    refused(-32601, c, "dance")
    refused(-32602, c, "create", session="../x", folder=a.work)
    refused(-32602, c, "create", session="s", folder="here")
    refused(-32602, c, "create", session="s", folder="~/work")
    assert "no such folder" in refused(-32603, c, "create", session="s", folder="/no/such")
    refused(-32602, c, "create", session="s", folder=a.work, settings={"provider": "nobody"})
    refused(-32602, c, "create", session="s", folder=a.work, environment={"A": 1})
    c.call("create", session="t", folder=a.work, settings={"effort": None})
    c.call("delete", session="t")
    c.call("create", session="s", folder=a.work)
    c.call("create", session="s", folder=a.work)
    refused(7, c, "send", session="none", text="x")
    refused(-32602, c, "send", session="s")
    refused(-32602, c, "send", session="s", text="x", mode="later")
    refused(-32602, c, "send", session="s", parts=[{"type": "image", "media-type": "image/png", "data": "!!!!"}])
    refused(-32602, c, "send", session="s", parts=[{"type": "image", "media-type": "image/png", "data": "AAAA"}])
    open(a.work + "/p.png", "wb").write(picture(7))
    outside = os.path.relpath(a.work + "/p.png", c.hello["files"])
    refused(-32602, c, "send", session="s", parts=[{"type": "image", "media-type": "image/png", "file": outside}])
    refused(3, c, "answer", session="s", id="x", value="allow")
    refused(3, c, "move", session="s", to="x", **{"from": "y"})
    refused(3, c, "label", session="s", id="x", text="y")
    assert kinds(a.records("s")) == ["created"]


def picture(width):
    return b"\x89PNG\r\n\x1a\n" + bytes(8) + width.to_bytes(4, "big") + (1).to_bytes(4, "big")


@case
def images_over_the_socket(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", delay=0.03, words=30))
    until(c, v, lambda v: v.live)
    parts = [{"type": "text", "text": "See"}, {"type": "image", "media-type": "image/png", "data": base64.b64encode(picture(7)).decode()}]
    c.call("send", session="s", parts=parts, request="r")
    [back] = c.call("take-back", session="s", request="t")["messages"]
    name = back["parts"][1]["file"]
    assert open(c.hello["files"] + "/" + name, "rb").read() == picture(7) and "data" not in back["parts"][1]
    assert c.call("take-back", session="s", request="t")["messages"] == [back]
    # It can be sent as it was given back.
    c.call("send", session="s", parts=back["parts"])
    until(c, v, lambda v: idle(v) and v.state["turn"] == 3)
    assert [r["body"]["parts"] for r in v.records if r["type"] == "user-message"][-1] == back["parts"]
    c.call("delete", session="s")
    assert os.listdir(c.hello["files"]) == []


@case
def moving_over_the_socket(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    for i in range(3):
        turn(c, v, "s", script("m%d" % i, [tool("bash", command="echo %d" % i)]))
    first = next(r for r in v.records if r["type"] == "user-message")
    third = [r for r in v.records if r["type"] == "user-message"][2]
    end = v.state["end"]
    wanted = dict(session="s", to=third["id"], request="mv", **{"from": end})
    moved = c.call("move", **wanted)
    assert moved == {"moved": "now", "messages": [{"id": third["id"], "parts": third["body"]["parts"], "origin": {"kind": "user"}}]}
    assert c.call("move", **wanted) == moved
    refused(3, c, "move", session="s", to=first["id"], **{"from": end})
    turn(c, v, "s", script("n"))
    c.call("label", session="s", id=third["id"], text="left")
    tree = c.call("tree", session="s")
    assert [n["text"] for n in tree["nodes"] if n.get("label") == "left"] and tree["end"] == v.state["end"]
    got = c.call("move", session="s", to=end, summary=True, instructions="Be brief.", **{"from": v.state["end"]})
    assert got["moved"] == "after-summary"
    until(c, v, lambda v: idle(v) and "summary" in v.records[-1]["body"])
    turn(c, v, "s", script("o"))
    assert c.call("fork", session="s", at=first["id"], to="f")["messages"][0]["id"] == first["id"]
    f = View()
    c.call("watch", session="f")
    c.call("unwatch", session="s")
    c.call("send", session="f", text=script("p"))
    until(c, f, lambda f: idle(f) and acks(f.records) == ["p"])
    good(a)


@case
def approvals_and_questions(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", [tool("bash", command="echo yes >> ran #approve"), tool("bash", command="echo no >> ran #approve"),
                                                   tool("ask", questions=[{"text": "Which?", "choices": ["red", "green"]}])]))
    until(c, v, lambda v: len(v.state["requests"]) == 3)
    a.kill()
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: len(v.state["requests"]) == 3 and v.state["activity"] == "waiting")
    commands = {id: p["arguments"] for r in v.records for id, p in calls_of(r).items()}
    for q in list(v.state["requests"]):
        answer = {"answers": {"1": "blue"}} if q["kind"] == "question" else {"value": "allow"} if "yes" in commands[q["call"]] else {"value": "deny", "words": "Not that."}
        given = c.call("answer", session="s", id=q["id"], request="r" + q["id"], **answer)
        # Sent again after its reply was lost, it is what it was; another one is too late.
        assert c.call("answer", session="s", id=q["id"], request="r" + q["id"], **answer) == given
        refused(3, c, "answer", session="s", id=q["id"], value="allow")
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert open(a.work + "/ran").read() == "yes\n"
    assert sorted(r[1] for r in results(v.records)) == ["denied", "done", "done"] and ("ask", "done", "blue") in results(v.records)
    assert any("Not that." in r[2] for r in results(v.records))
    good(a)


@case
def subagents(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [tool("subagent", task=script("k1"), model="claude-haiku-5-5"), tool("subagent", task=script("k2", fault="always-too-long")),
                                  tool("subagent", task=5)]))
    said_ = sorted(results(v.records), key=lambda r: r[1])
    assert said_[0][1] == "done" and said_[0][2].startswith("ack:k1;"), said_
    assert sorted(r[2] for r in said_[1:])[1] == "task must be a string" and "The subagent failed: " in sorted(r[2] for r in said_[1:])[0], said_
    child = next(r["body"]["details"]["session"] for r in v.records if r["type"] == "tool-result" and r["body"]["outcome"] == "done")
    assert [r["body"]["model"] for r in a.records(child) if r["type"] == "model-started"] == ["claude-haiku-5-5"]
    turns = v.state["turn"]
    c.call("send", session="s", text=script("m2", [tool("subagent", task=script("k3", [tool("bash", command="sleep 60")]))]))
    until(c, v, lambda v: v.state["children"] and v.state["children"][0]["activity"] == "working")
    wait_for(lambda: a.groups())
    start = time.time()
    c.call("cancel", session="s", turn=turns)
    until(c, v, lambda v: idle(v) and v.state["turn"] > turns)
    assert time.time() - start < 4 and results(v.records)[-1][1] == "cancelled"
    wait_for(lambda: not a.groups())


def background(command, **more):
    return tool("bash", command=command, background=True, **more)


def news(v):
    return [text_of(r["body"]["parts"]) for r in v.records if r["type"] == "work-told"]


@case
def work_that_goes_on(a):
    """A command and an agent go on after their turn, through a kill and a restart; they are read, sent there, and stopped."""
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [background("echo on; sleep 1.5; echo x >> ran; echo off"), tool("subagent", task=script("k1", [tool("bash", command="sleep 1; echo y >> ran")]), background=True)]))
    works = {w["tool"]: w for w in v.state["work"]}
    assert v.state["activity"] == "idle" and set(works) == {"bash", "subagent"} and works["subagent"]["session"].startswith("s."), v.state
    assert v.state["children"][0]["work"] == works["subagent"]["work"]
    assert {e["session"]: e.get("work") for e in c.call("list")["sessions"]}["s"] == 2
    a.kill()
    a.serve()
    c = again(a, v)
    assert len(c.call("state", session="s")["work"]) == 2
    a.command("restart")
    a.process.wait()
    c = again(a, v)
    until(c, v, lambda v: idle(v) and not v.state["work"] and len(news(v)) == 2)
    assert sorted(open(a.work + "/ran").read().split()) == ["x", "y"]
    assert any("has ended: done]\non\noff\n" in t for t in news(v)) and any("has ended: done]\nack:; reply 1 to k1." in t for t in news(v)), news(v)
    c.call("send", session="s", text=script("m2", [tool("bash", command="echo here; sleep 50")]))
    until(c, v, lambda v: any(t[0] == "here\n" for t in v.live.values()))
    call = [r for r in v.records if r["type"] == "tool-started"][-1]["body"]["call"]
    name = c.call("send-to-background", session="s", call=call)["work"]
    refused(3, c, "send-to-background", session="s", call="none")
    until(c, v, lambda v: idle(v) and v.state["work"])
    assert c.call("read-work", session="s", work=name) == {"text": "here\n", "at": 0, "running": True}
    assert c.call("read-work", session="s", work=name, **{"from": 3})["text"] == "e\n"
    refused(3, c, "message-work", session="s", work=name, text="x")
    c.call("stop-work", session="s", work=name)
    wait_for(lambda: not a.groups())
    until(c, v, lambda v: idle(v) and not v.state["work"])
    assert not os.path.isdir(a.data + "/calls/s") or not os.listdir(a.data + "/calls/s")
    turns = v.state["turn"]
    turn(c, v, "s", script("m3"))
    assert v.state["turn"] == turns + 1 and "has ended: cancelled]" in news(v)[-1]
    # A stop that was promised holds, though Chai ends just after.
    turn(c, v, "s", script("m4", [background("trap '' TERM; echo deaf; sleep 40; echo z >> ran")]))
    turns = v.state["turn"]
    wait_for(lambda: "deaf" in c.call("read-work", session="s", work=v.state["work"][0]["work"])["text"])
    c.call("stop-work", session="s")
    a.kill()
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: idle(v) and not v.state["work"])
    assert not a.groups() and v.state["turn"] == turns
    good(a)


@case
def a_reboot_while_work_goes_on(a):
    """What became of it is not known, which starts no turn; the user is told, and so is the model with his next message."""
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [background("echo on; sleep 60")]))
    wait_for(lambda: c.call("read-work", session="s", work="bash-1")["text"])
    a.kill()
    a.reboot()
    for r in v.records:
        if r["type"] == "tool-started":
            r["body"] = json.loads(a.query("SELECT body FROM record WHERE type = 'tool-started'")[0][0])
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: idle(v) and not v.state["work"])
    assert [r["body"]["text"] for r in v.records if r["type"] == "notice"] == ["It is not known what became of bash-1."] and v.state["turn"] == 2
    turn(c, v, "s", script("m2"))
    assert "The machine restarted while the command ran." in news(v)[0]
    good(a)


@case
def work_that_no_model_called(a):
    """It goes on through a kill and a reboot, and its end does what whoever began it said."""
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1"))
    begin = lambda command, **more: c.call("test/begin", session="s", tool="bash", arguments={"command": command}, **more)["work"]
    first = dict(command="echo x >> ran; echo on; sleep 1; echo off", user=True, end="starts-turn", request="r1")
    assert begin(**first) == begin(**first) == "bash-1"
    assert begin("echo quiet") == "bash-2"
    until(c, v, lambda v: [w["work"] for w in v.state["work"]] == ["bash-1"] and any(r["type"] == "work-started" for r in v.records))
    assert v.state["activity"] == "idle" and v.state["work"][0]["origin"] == {"kind": "user"} and v.state["work"][0]["end"] == "starts-turn", v.state
    a.kill()
    a.serve()
    c = again(a, v)
    assert begin(**first) == "bash-1"
    until(c, v, lambda v: idle(v) and not v.state["work"] and v.state["turn"] == 3)
    assert open(a.work + "/ran").read() == "x\n" and len(news(v)) == 1 and "The user ran bash with " in news(v)[0] and news(v)[0].endswith("has ended: done]\non\noff\n"), news(v)
    assert [r["body"]["origin"] for r in v.records if r["type"] == "work-begun"][1] == {"kind": "plugin", "name": "init"}
    begin("echo on; sleep 60", user=True, end="starts-turn")
    wait_for(lambda: "on" in c.call("read-work", session="s", work="bash-3")["text"])
    a.kill()
    a.reboot()
    for r in v.records:
        if r["type"] == "work-started":
            r["body"] = json.loads(a.query("SELECT body FROM record WHERE n = ?", r["n"])[0][0])
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: idle(v) and not v.state["work"])
    assert [r["body"]["text"] for r in v.records if r["type"] == "notice"] == ["It is not known what became of bash-3."] and v.state["turn"] == 3
    turn(c, v, "s", script("m2"))
    assert len(news(v)) == 2 and "The machine restarted while the command ran." in news(v)[1]
    good(a)


@case
def a_child_that_asks_its_parent(a):
    """It has its parent's conversation, asks it, and is asked again."""
    os.makedirs(a.settings + "/agents")
    open(a.settings + "/agents/second.md", "w").write("---\ndescription: Goes on from here\ncontext: parent\n---\nYou are the second.\n")
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1"))
    c.call("send", session="s", text=script("m2", [tool("subagent", agent="second", task="look")]))
    until(c, v, lambda v: any(r["type"] == "tool-result" for r in v.records), 30)
    child = v.records[-1]["body"].get("details", {}).get("session") or next(r for r in v.records if r["type"] == "tool-result")["body"]["details"]["session"]
    until(c, v, lambda v: idle(v) and v.state["turn"] == 3)
    forked = next(r for r in a.records(child) if r["type"] == "forked")
    assert forked["body"]["parent"]["session"] == "s"
    entries = [e for e in a.vendor.entries() if e.get("session") in ("s", child)]
    first = next(e for e in entries if e["session"] == child)
    before = [e for e in entries if e["session"] == "s"][1]
    assert first["prefix"] == before["prefix"] and first["items"][:len(before["items"])] == before["items"] != [], (first, before)
    w = View()
    c.call("watch", session=child)
    until(c, w, idle)
    turn(c, w, child, script("k1", [tool("ask", parent=True, questions=[{"text": "Which?"}])]))
    assert results(w.records)[-1][1] == "failed" and "does not wait" in results(w.records)[-1][2], results(w.records)
    c.call("unwatch", session=child)
    c.notes = []
    c = again(a, v)
    c.call("send", session="s", text=script("m3", [tool("subagent", task=script("k2", [tool("ask", parent=True, questions=[{"text": "Which?"}])]))], mute=True))
    until(c, v, lambda v: v.state["children"] and v.state["children"][0]["requests"] and "work-asked" in kinds(v.records))
    a.kill()
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: idle(v) and v.state["work"])
    assert any("asks you, and waits for your answer]\n1. Which?" in t for t in news(v)), news(v)
    message = dict(session="s", work=v.state["work"][0]["work"], text="That one.", request="q")
    sent = c.call("message-work", **message)
    until(c, v, lambda v: idle(v) and not v.state["work"])
    assert c.call("message-work", **message) == sent
    refused(3, c, "message-work", **dict(message, request="another"))
    asker = [s for s in a.sessions() if s.startswith("s.") and s != child][0]
    assert results(a.records(asker)) == [("ask", "done", "That one.")]
    good(a)


@case
def what_clients_can_list_find_and_take_elsewhere(a):
    os.makedirs(a.settings + "/skills/tides")
    open(a.settings + "/skills/tides/SKILL.md", "w").write("---\nname: tides\ndescription: When it turns\n---\nx\n")
    a.serve()
    c = a.client()
    models = c.call("models")["models"]
    haiku = next(m for m in models if m["provider"] == "anthropic" and m["name"] == "claude-haiku-5-5")
    assert haiku["window"] == 1000000 and "low" in haiku["efforts"]
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [tool("read", path="nothing.txt")]))
    assert [s["name"] for s in c.call("skills")["skills"]] == [s["name"] for s in c.call("skills", session="s")["skills"]] == ["tides"]
    refused(-32603, c, "skills", session="none")
    c.call("create", session="t", folder=a.base)
    assert [e["session"] for e in c.call("list", search="NOTHING.txt")["sessions"]] == ["s"]
    assert [e["session"] for e in c.call("list", search=a.base)["sessions"]] in (["s", "t"], ["t", "s"])
    whole = a.command("export", "s").stdout
    open(a.base + "/s.jsonl", "w").write(whole)
    r = a.command("import", a.base + "/s.jsonl")
    assert r.returncode == 0, r
    copy = r.stdout.strip()
    assert a.records(copy) == v.records and a.command("export", copy).stdout == whole
    w = View()
    c.call("watch", session=copy)
    turn(c, w, copy, script("m2"))
    refused(8, c, "import", session="x", records=[{"n": 1}])
    # Nobody here was asked about what somebody else had begun.
    record = lambda n, type, body: json.dumps({"n": n, "id": "r%d" % n, "type": type, "version": 1, "unknown": "stop", "time": 1, "body": body}) + "\n"
    open(a.base + "/theirs.jsonl", "w").write(record(1, "created", {"folder": a.work}) + record(2, "work-begun", {
        "work": "bash-1", "call": "w1", "tool": "bash", "arguments": {"command": "touch ran"}, "origin": {"kind": "user"}, "end": "shown"}))
    theirs = a.command("import", a.base + "/theirs.jsonl").stdout.strip()
    assert [r["body"].get("outcome") for r in a.records(theirs)] == [None, None, "cancelled"] and not os.path.exists(a.work + "/ran"), a.records(theirs)
    good(a)


def repository(folder):
    os.makedirs(folder)
    git = lambda *args: subprocess.run(["git", "-C", folder, "-c", "user.name=a", "-c", "user.email=a@b", *args], check=True, capture_output=True)
    git("init", "-q", "-b", "main")

    def commit(files):
        for name, text in files.items():
            os.makedirs(os.path.dirname(folder + "/" + name), exist_ok=True)
            open(folder + "/" + name, "w").write(text)
        git("add", "-A")
        git("commit", "-q", "-m", "x")
        return git("rev-parse", "HEAD").stdout.decode().strip()
    return commit


@case
def plugins_from_git(a):
    """Also with libraries of their own and of others, which the program compiles; an update that does not load is not used."""
    library = repository(a.base + "/chez-words")
    words = library({"src/words.sls": '(library (words) (export said) (import (chezscheme)) (define (said text) (string-upcase text)))'})
    source = a.base + "/plugin"
    commit = repository(source)

    def plugin(text):
        return commit({
            "chai.manifest": '(library chez-words (git "file://%s/chez-words") (commit "%s") (library-directories ("src" . "build/obj/src")) (build))' % (a.base, words),
            "src/own.sls": '(library (own) (export own) (import (chezscheme)) (define own "%s"))' % text,
            "plugin.ss": '(import (own) (words)) (register-method! "says" (lambda (params) (said own)))'})
    first = plugin("one")
    a.init('(use-plugin "file://%s")' % source)
    a.serve()
    assert a.client().call("says") == "ONE", a.logged()
    second = plugin("two")
    r = a.command("update")
    assert r.returncode == 0 and "file://%s: %s, before %s" % (source, second[:10], first[:10]) in r.stdout and "chai restart" in r.stdout, r
    assert "has nothing new" in a.command("update").stdout
    assert a.client().call("says") == "ONE"
    a.command("restart")
    a.process.wait()
    assert a.client().call("says") == "TWO"
    commit({"plugin.ss": "(car 1)"})
    r = a.command("update")
    assert r.returncode == 1 and "did not load, and the old one is kept: car: 1 is not a pair" in r.stderr, r
    assert not [n for n in os.listdir(a.data) if n.startswith("trial-")], os.listdir(a.data)
    a.command("restart")
    assert a.client().call("says") == "TWO", a.logged()
    assert os.listdir(a.data + "/compiled") and not [f for f, _, names in os.walk(a.data + "/plugins") for n in names if n.endswith(".so")]
    a.command("stop")
    a.init('(use-plugin "file://%s" [commit "%s"] [required])' % (source, first))
    a.serve()
    assert a.client().call("says") == "ONE"


@case
def without_a_model(a):
    """The user is told what to write where, and the session goes on once he has."""
    path = a.settings + "/init.ss"
    whole = open(path).read()
    open(path, "w").write("")
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1"))
    said = v.state["last-turn"]["message"]
    assert "No provider is chosen" in said and path in said and "set-default-settings!" in said, said
    a.kill()
    open(path, "w").write(whole)
    a.serve()
    c = again(a, v)
    c.go_on("s")
    until(c, v, lambda v: idle(v) and v.state["turn"] == 3)
    assert acks(v.records) == ["m1"], v.records[8:]


@case
def what_a_new_session_would_start_with(a):
    """defaults says it without making one, and it is what the session then has."""
    a.init("(define-agent \"careful\" [model \"claude/claude-sonnet-5-6\"] [effort \"high\"] [mode \"ask\"])\n"
           "(set-default-settings! '((agent . \"careful\") (steps . 7)))")
    os.makedirs(a.work + "/.chai")
    open(a.work + "/.chai/init.ss", "w").write("(set-default-settings! '((steps . 9) (agent . \"gone\")))")
    plain = a.base + "/plain"
    os.mkdir(plain)
    a.serve()
    c = a.client()

    def has(session):
        state = c.call("state", session=session)
        return dict(state["settings"], agent=state["agent"])

    def agrees(session, folder):
        given = c.call("defaults", folder=folder)["settings"]
        c.call("create", session=session, folder=folder)
        assert has(session) == given, (has(session), given)
        return given

    given = c.call("defaults", folder=a.work)["settings"]
    assert c.call("list")["sessions"] == []
    # Before the folder is trusted, its project counts for nothing.
    assert {k: given[k] for k in ("agent", "model", "effort", "mode", "steps", "provider")} == {
        "agent": "careful", "model": "claude-sonnet-5-6", "effort": "high", "mode": "ask", "steps": 7, "provider": "claude"}, given
    assert c.call("defaults")["settings"] == given
    assert agrees("u", a.work) == given and agrees("s", plain) == given
    v = View()
    c.call("watch", session="s")
    until(c, v, lambda v: v.state)
    turn(c, v, "s", script("m1"))
    assert has("s") == given, has("s")
    c.call("trust", folder=a.work, trusted=True)
    theirs = c.call("defaults", folder=a.work)["settings"]
    assert theirs["agent"] == "gone" and theirs["steps"] == 9 and theirs["mode"] == "allow", theirs
    agrees("t", a.work)


@case
def what_a_new_session_with_settings_would_start_with(a):
    """defaults and create agree on it, and refuse the same in the same words."""
    a.serve()
    c = a.client()
    defaults = lambda settings: c.call("defaults", folder=a.work, settings=settings)["settings"]
    assert defaults({})["mode"] == c.call("defaults")["settings"]["mode"] == "allow"
    plan = defaults({"agent": "plan"})
    assert (plan["agent"], plan["mode"]) == ("plan", "read-only"), plan
    assert c.call("defaults", settings={"agent": "plan"})["settings"] == plan
    os.mkdir(a.base + "/other")
    given = [{"agent": "plan"}, {"agent": "plan", "mode": "ask"}, {"mode": "ask", "effort": "high"}, {"agent": None}, {"model": None, "steps": 3},
             {"provider": "gpt", "model": "gpt-5.6-sol", "name": "N", "metadata": {"a": 1}}, {"folder": a.base + "/other"}]
    for i, settings in enumerate(given):
        would = defaults(settings)
        c.call("create", session="s%d" % i, folder=a.work, settings=settings)
        state = c.call("state", session="s%d" % i)
        assert dict(state["settings"], agent=state["agent"]) == would, (settings, state, would)
    v = View()
    c.call("watch", session="s0")
    until(c, v, lambda v: v.state)
    turn(c, v, "s0", script("m1", [tool("bash", command="touch made")]))
    assert v.state["settings"]["mode"] == "read-only" and not os.path.exists(a.work + "/made")
    count = len(c.call("list")["sessions"])

    def refusal(method, params):
        try:
            c.call(method, **params)
        except Refused as e:
            return e.args
        raise AssertionError("%s took %s" % (method, params))

    for folder, settings in [(a.work, {"agent": "none"}), (a.work, {"mode": "none"}), (a.work, {"steps": 0}), (a.work, {"colour": 1}), (a.work, 1),
                             (a.base + "/none", {}), ("here", {})]:
        said = [refusal("create", {"session": "x", "folder": folder, "settings": settings}), refusal("defaults", {"folder": folder, "settings": settings})]
        assert said[0] == said[1], said
    assert len(c.call("list")["sessions"]) == count


@case
def what_agents_files_say_reaches_the_model(a):
    open(a.settings + "/AGENTS.md", "w").write("Say it in French.")
    open(a.work + "/AGENTS.md", "w").write("Use tabs.")
    os.makedirs(a.work + "/.agents/skills/deploy")
    open(a.work + "/.agents/skills/deploy/SKILL.md", "w").write("---\nname: deploy\ndescription: How to deploy\n---\nRun it.\n")
    a.serve()
    c = a.client()
    assert c.call("trust", folder=a.work, trusted=True) == {"trusted": True}
    v = open_session(a, c)
    turn(c, v, "s", script("m1"))
    prompts = lambda: ["\n".join(s["text"] for s in r["body"]["sections"]) for r in v.records if r["type"] == "context-opened"]
    [system] = prompts()
    assert system.index("French") < system.index("tabs") < system.index("deploy: How to deploy"), system
    open(a.work + "/AGENTS.md", "w").write("Use spaces.")
    turn(c, v, "s", script("m2"))
    c.call("reload", session="s")
    until(c, v, lambda v: idle(v) and kinds(v.records).count("context-opened") == 2)
    assert "Use spaces." in prompts()[-1]


@case
def one_of_what_waits(a):
    """One waiting message is taken back or changed, and those that come with settings have them for their turn."""
    a.serve()
    c = a.client()
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", delay=0.03, words=40))
    until(c, v, lambda v: v.live)
    ids = [c.call("send", session="s", text=script(m), typed="as " + m, settings={"model": "claude-haiku-5-5"})["id"] for m in ("m2", "m3", "m4")]
    [back] = c.call("take-back", session="s", id=ids[0])["messages"]
    assert back["id"] == ids[0] and back["typed"] == "as m2" and back["settings"] == {"model": "claude-haiku-5-5"}
    changed = c.call("send", session="s", text=script("m5"), replaces=ids[1])["id"]
    refused(3, c, "send", session="s", text="x", replaces=ids[1])
    assert [q["id"] for q in c.call("state", session="s")["queue"]] == [changed, ids[2]]
    refused(-32602, c, "send", session="s", text="x", mode="steer", settings={"model": "m"})
    refused(-32602, c, "send", session="s", text="x", settings={"folder": "/"})
    until(c, v, lambda v: idle(v) and v.state["turn"] == 4)
    assert acks(v.records) == ["m1", "m5", "m4"]
    assert [r["body"]["model"] for r in v.records if r["type"] == "model-started"] == ["claude-opus-5-6"] * 2 + ["claude-haiku-5-5"]
    good(a)


def answer(c, session, request, value, **k):
    c.call("answer", session=session, id=request["id"], value=value, **k)


@case
def answers_that_last(a):
    """Yes for this session and for always, to questions that outlive Chai, and what a client's tool touches."""
    a.init('(set-default-settings! \'((mode . ask) (rules (edit "*.lock" deny) (bash "git push*" ask))))')
    a.serve()
    c = a.client(instance="editor", run="1")
    v = open_session(a, c)
    editor = dict(EVAL, name="change", touches={"action": "edit", "paths": ["file"]})
    c.call("offer-tools", session="s", tools=[editor])
    c.call("send", session="s", text=script("m1", [tool("bash", command="echo a >> ran && echo b >> ran2")]))
    until(c, v, lambda v: v.state["requests"])
    a.kill()
    a.serve()
    c = again(a, v, instance="editor", run="1")
    until(c, v, lambda v: v.state["requests"])
    [q] = v.state["requests"]
    assert q["kind"] == "approval" and q["action"] == "bash" and q["resources"] == ["echo a >> ran", "echo b >> ran2"] and "proposed" not in q, q
    refused(3, c, "answer", session="s", id=q["id"], value="allow", scope="always")
    answer(c, "s", q, "allow", scope="session")
    until(c, v, idle)
    turn(c, v, "s", script("m2", [tool("bash", command="echo a >> ran && echo b >> ran2")]))
    assert open(a.work + "/ran").read() == "a\na\n"
    c.call("send", session="s", text=script("m3", [tool("bash", command="mkdir made")]))
    until(c, v, lambda v: v.state["requests"])
    a.kill()
    a.serve()
    c = again(a, v, instance="editor", run="1")
    until(c, v, lambda v: v.state["requests"])
    [q] = v.state["requests"]
    assert q["proposed"] == {"folder": a.work, "rules": [{"action": "bash", "pattern": "mkdir *", "effect": "allow"}]}, q
    answer(c, "s", q, "allow", scope="always")
    until(c, v, idle)
    assert '"%s":\n  "bash mkdir *": allow\n' % a.work in open(a.settings + "/allowed.rules").read()
    a.kill()
    a.serve()
    c = again(a, v, instance="editor", run="1")
    until(c, v, idle)
    turn(c, v, "s", script("m4", [tool("bash", command="mkdir made2")]))
    [started] = [r for r in v.records if r["type"] == "tool-started" and "rule" in r["body"]]
    assert started["body"]["rule"] == {"action": "bash", "pattern": "mkdir *", "effect": "allow", "from": "allowed.rules"}
    assert os.path.isdir(a.work + "/made2")
    # The client's tool never sees a call that a rule forbids.
    turn(c, v, "s", script("m5", [tool("change", file="x.lock")]))
    assert results(v.records)[-1][1] == "denied" and '"edit *.lock" of your settings' in results(v.records)[-1][2]
    c.call("send", session="s", text=script("m6", [tool("change", file="x"), tool("bash", command="git push")]))
    until(c, v, lambda v: len(v.state["requests"]) == 2)
    ask = {q["action"]: q for q in v.state["requests"]}
    assert ask["edit"]["resources"] == [a.work + "/x"] and ask["edit"]["patterns"] == [a.work + "/*"]
    assert ask["bash"]["rule"]["from"] == "your settings" and "proposed" not in ask["bash"]
    answer(c, "s", ask["edit"], "stop")
    until(c, v, idle)
    assert {r[1] for r in results(v.records)[-2:]} == {"cancelled"}
    good(a)


@case
def a_project_that_is_trusted(a):
    os.makedirs(a.work + "/.chai/agents")
    open(a.work + "/.chai/agents/tester.md", "w").write("---\ndescription: Tests\ntools: [read]\n---\nTest it.\n")
    open(a.work + "/.chai/init.ss", "w").write('(register-tool! (make-agent-tool "local" "Of here" \'(("type" . "object")) (lambda (call) (done "local"))))')
    a.serve()
    c = a.client()
    names = lambda **k: {x["name"] for x in c.call("agents", **k)["agents"]}
    assert names() == names(folder=a.work) == {"chai", "plan", "explore"}
    assert [m["name"] for m in c.call("modes")["modes"]] == ["allow", "ask", "read-only"]
    v = open_session(a, c)
    c.call("send", session="s", text=script("m1", [tool("local")]))
    until(c, v, lambda v: v.state["requests"] and v.state["queue"])
    a.kill()
    a.serve()
    c = again(a, v)
    until(c, v, lambda v: v.state["requests"] and v.state["activity"] == "waiting" and v.state["reason"] == "trust")
    assert "model-started" not in kinds(v.records)
    answer(c, "s", v.state["requests"][0], "allow")
    until(c, v, lambda v: idle(v) and v.state["turn"] == 2)
    assert results(v.records) == [("local", "done", "local")]
    assert names(folder=a.work) == names(session="s") == names() | {"tester"}
    c.call("create", session="t", folder=a.work, settings={"agent": "tester"})
    assert c.call("state", session="t")["settings"]["tools"] == ["read"]
    refused(-32602, c, "create", session="u", folder=a.base, settings={"agent": "tester"})
    # Code that has changed is asked about, with the files to look at, and the question outlives Chai too.
    open(a.work + "/.chai/init.ss", "a").write("\n(system \"touch ran\")")
    a.command("restart")
    a.process.wait()
    c = again(a, v)
    c.call("send", session="s", text=script("m1b"))
    until(c, v, lambda v: v.state["requests"] and v.state["queue"])
    [q] = v.state["requests"]
    assert q["resources"] == [a.work, a.work + "/.chai/init.ss"] and "init.ss (changed)" in q["text"], q
    a.kill()
    a.serve()
    c = again(a, v)
    assert not os.path.exists(a.work + "/ran") and v.records[-1]["type"] == "user-message"
    assert c.call("trust", folder=a.work + "/", trusted=True) == {"trusted": True}
    until(c, v, lambda v: idle(v) and v.state["turn"] == 3)
    # Taken back, it counts no more; the session keeps the agent that it has.
    assert c.call("trust", folder=a.work, trusted=False) == {"trusted": False}
    assert "tester" not in names(session="s") and c.call("state", session="t")["agent"] == "tester"
    turn(c, v, "s", script("m2", [tool("local")]))
    assert results(v.records)[-1][1] == "not-run"
    good(a)


@case
def switching_agents(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [tool("bash", command="echo a >> ran")]))
    assert v.state["agent"] == "chai"
    c.call("settings", session="s", settings={"agent": "plan"})
    turn(c, v, "s", script("m2", [tool("bash", command="echo b >> ran"), tool("ls")]))
    assert sorted(r[:2] for r in results(v.records)[1:]) == [("bash", "not-run"), ("ls", "done")]
    c.call("settings", session="s", settings={"agent": "chai"})
    turn(c, v, "s", script("m3", [tool("bash", command="echo c >> ran")]))
    assert open(a.work + "/ran").read() == "a\nc\n" and kinds(v.records).count("context-opened") == 1
    [told, withdrawn] = [r["body"] for r in v.records if r["type"] == "instruction"]
    assert told["section"] == withdrawn["section"] == "agent" and "reads" in told and "reads" not in withdrawn, (told, withdrawn)
    good(a)


@case
def the_list_of_sessions_is_watched(a):
    a.serve()
    w, c = a.client(), a.client()
    c.call("create", session="old", folder=a.work)
    w.call("watch-list")

    def listed(id, ready, seconds=10):
        end = time.time() + seconds
        while time.time() < end:
            m = w.note(max(0.01, end - time.time()))
            if m["method"] == "listed" and m["params"]["session"]["session"] == id and ready(m["params"]["session"]):
                return m["params"]["session"]
        raise TimeoutError("nothing was told of " + id)
    c.call("create", session="s", folder=a.work, settings={"metadata": {"mine": 1}})
    assert listed("s", lambda e: True)["metadata"] == {"mine": 1}
    c.call("settings", session="s", settings={"metadata": {"yours": 2}, "name": "N"})
    entry = listed("s", lambda e: e.get("name") == "N")
    assert entry["metadata"] == {"mine": 1, "yours": 2} and entry["folder"] == a.work and entry["activity"] == "idle"
    c.call("send", session="s", text=script("m1", [tool("ask", questions=[{"text": "Which?", "choices": ["red", "green"]}])]))
    assert listed("s", lambda e: e["activity"] == "waiting")["reason"] == "question"
    assert {e["session"]: e["activity"] for e in c.call("list")["sessions"]} == {"s": "waiting", "old": "idle"}
    c.call("cancel", session="s", turn=1)
    listed("s", lambda e: e["activity"] == "idle")
    c.call("fork", session="s", to="f")
    assert listed("f", lambda e: True)["forked-from"] == "s"
    c.call("delete", session="f")
    while (m := w.note(10))["method"] != "deleted":
        pass
    assert m["params"] == {"session": "f"}
    w.call("unwatch-list")
    c.call("settings", session="s", settings={"name": "M"})
    try:
        while True:
            assert w.note(0.3)["params"]["session"].get("name") != "M"
    except TimeoutError:
        pass


@case
def agents_and_a_plugins_own_methods(a):
    a.init("""
(change-agent! "plan" '((description . "Only plans") (text . "Only plan.") (mode . #f) (tools "read" "ask")))
(register-method! "count" (lambda (params) (tell-clients! "counted" 1) (list (cons "n" (+ 1 (cdr (assoc "n" params)))))))
(register-method! "fails" (lambda (params) (car 1)))""")
    a.serve()
    c, d = a.client(), a.client()
    agents = {x["name"]: x for x in c.call("agents")["agents"]}
    assert set(agents) == {"chai", "plan", "explore"} and agents["plan"] == {"name": "plan", "description": "Only plans"}, agents
    assert c.call("count", n=2) == {"n": 3}
    assert d.note(10) == {"jsonrpc": "2.0", "method": "event", "params": {"name": "counted", "value": 1}}
    refused(-32603, c, "fails")
    refused(-32601, c, "nothing")
    v = open_session(a, c, settings={"agent": "plan"})
    turn(c, v, "s", script("m1", [tool("bash", command="echo x > made")]))
    assert results(v.records)[0][1] == "not-run" and not os.path.exists(a.work + "/made")
    assert v.state["agent"] == "plan" and v.state["settings"]["tools"] == ["read", "ask"]
    refused(-32602, c, "settings", session="s", settings={"agent": "none"})
    turn(c, v, "s", script("m2"))
    c.call("settings", session="s", settings={"agent": None})
    turn(c, v, "s", script("m3", [tool("bash", command="echo x > made")]))
    assert os.path.exists(a.work + "/made") and kinds(v.records).count("context-opened") == 1
    good(a)


ACCOUNT = """
(register-account! "%s"
  (lambda (s)
    (define page (sign-in-page! s "http://127.0.0.1/back"))
    (sign-in-show! s (string-append "https://login.example.com/?state=" (sign-in-state s) "&page=" page))
    (save-secret! "%s" (json-ref (sign-in-answer s) "code"))
    (or (sign-in-account s) "me"))
  (lambda (account) (forget-secret! "%s"))
  (lambda () (if (secret "%s") '("me") '())))"""


def as_browser(address, **fields):
    """Goes where the vendor would send it: the status, or None where nobody answers."""
    state, page = address.split("?state=")[1].split("&page=")
    try:
        return urllib.request.urlopen(page + "?" + urllib.parse.urlencode(dict({"state": state}, **fields)), timeout=10).status
    except urllib.error.HTTPError as e:
        return e.code
    except urllib.error.URLError:
        return None


def note_of(c, method, id, timeout=20):
    while (m := c.note(timeout)).get("method") != method or m["params"]["id"] != id:
        pass
    return m["params"]


@case
def signing_in(a):
    a.init(ACCOUNT % (("here",) * 4))
    a.serve()
    c, d = a.client(), a.client()
    assert c.call("accounts") == {"accounts": [{"name": "here", "accounts": []}]}
    refused(-32602, c, "sign-in", id="1", name="nothing")
    assert c.call("sign-in", id="1", name="here") == {}
    shown = note_of(c, "sign-in-shown", "1")
    assert set(shown) == {"id", "address"}, shown
    refused(-32602, c, "sign-in", id="1", name="here")
    # It belongs to the client that began it.
    refused(-32602, d, "answer-sign-in", id="1", text="x")
    refused(-32602, d, "stop-sign-in", id="1")
    assert as_browser(shown["address"], state="other", code="x") == 400
    refused(-32602, c, "answer-sign-in", id="1", text="http://127.0.0.1/back?code=x&state=other")
    assert c.call("answer-sign-in", id="1", text="s3cret") == {}
    assert note_of(c, "signed-in", "1") == {"id": "1", "account": "me"}
    assert c.call("accounts")["accounts"] == [{"name": "here", "accounts": [{"name": "me"}]}]
    assert as_browser(shown["address"], code="y") is None
    [secret] = os.listdir(a.data + "/secrets")
    assert stat.S_IMODE(os.stat(a.data + "/secrets/" + secret).st_mode) == 0o600
    refused(8, c, "sign-out", name="here", account="you")
    assert c.call("sign-out", name="here") == {"account": "me"} and not os.listdir(a.data + "/secrets")
    refused(8, c, "sign-out", name="here")
    c.call("sign-in", id="2", name="here", account="work")
    shown = note_of(c, "sign-in-shown", "2")
    assert as_browser(shown["address"], code="s3cret") == 200
    assert note_of(c, "signed-in", "2") == {"id": "2", "account": "work"}
    c.call("sign-in", id="3", name="here")
    shown = note_of(c, "sign-in-shown", "3")
    c.call("stop-sign-in", id="3")
    assert note_of(c, "signed-in", "3") == {"id": "3", "problem": "it was stopped"}
    wait_for(lambda: as_browser(shown["address"], code="x") is None)
    # A client that leaves takes with it what it began.
    c.call("sign-in", id="4", name="here")
    shown = note_of(c, "sign-in-shown", "4")
    assert as_browser(shown["address"], state="other") == 400
    c.close()
    wait_for(lambda: as_browser(shown["address"], state="other") is None)
    try:
        raise AssertionError(d.note(0.2))
    except TimeoutError:
        pass
    assert "s3cret" not in a.logged()


@case
def signing_in_from_a_project_and_by_command(a):
    # As the system names the folder that a command runs in: on macOS /var is a link.
    work = os.path.realpath(a.work)
    a.init(ACCOUNT % (("here",) * 4))
    os.makedirs(work + "/.chai")
    open(work + "/.chai/init.ss", "w").write(ACCOUNT % (("theirs",) * 4))
    a.serve()
    c = a.client()
    c.call("trust", folder=work, trusted=True)
    c.call("create", session="s", folder=work)
    names = lambda **k: [x["name"] for x in c.call("accounts", **k)["accounts"]]
    assert names() == ["here"] and set(names(folder=work)) == set(names(session="s")) == {"here", "theirs"}
    refused(-32602, c, "sign-in", id="1", name="theirs")
    c.call("sign-in", id="1", name="theirs", folder=work)
    assert as_browser(note_of(c, "sign-in-shown", "1")["address"], code="x") == 200
    assert note_of(c, "signed-in", "1")["account"] == "me"
    refused(8, c, "sign-out", name="theirs")
    assert c.call("sign-out", name="theirs", folder=work) == {"account": "me"}

    def command(*arguments, cwd=work, give=None):
        """GIVE gets the address that is shown, and gives what to type."""
        p = subprocess.Popen([PROGRAM, *arguments], env=a.environment, cwd=cwd, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        out = ""
        while give and "https://" not in out:
            out += p.stdout.readline()
        rest, err = p.communicate(give(out.split()[-1]) if give else "", timeout=30)
        return p.returncode, out + rest, err

    assert command("accounts", cwd=a.home)[:2] == (0, "here        not signed in\n")
    assert sorted(command("accounts")[1].splitlines()) == ["here        not signed in", "theirs      not signed in"]
    code, out, err = command("sign-in", "theirs", "work", give=lambda address: str(as_browser(address, code="x"))[:0])
    assert code == 0 and out.endswith("\nSigned in to theirs as work.\n") and err == "", (code, out, err)
    assert "theirs      me\n" in command("accounts")[1]
    code, out, err = command("sign-in", "here", give=lambda address: "http://127.0.0.1/back?code=x&state=other\nx\n")
    assert code == 0 and out.endswith("\nSigned in to here as me.\n") and "does not belong to the sign-in" in err, (code, out, err)
    code, out, err = command("sign-in", "here", give=lambda address: str(as_browser(address, error="access_denied"))[:0])
    assert code == 2 and err == "chai: not signed in: it was refused: access_denied\n", (code, out, err)
    assert command("sign-out", "theirs") == (0, "Signed out of theirs, account me.\n", "")
    code, out, err = command("sign-out", "theirs", cwd=a.home)
    assert code == 2 and "nothing named theirs can be signed in to" in err, (code, out, err)


@case
def what_the_tree_shows(a):
    a.serve()
    c = a.client()
    v = open_session(a, c)
    turn(c, v, "s", script("m1", [tool("read", path="nothing.txt")]), typed="/look")
    c.call("send", session="s", text=script("m2", delay=0.05, words=60))
    until(c, v, lambda v: any(len(t[0]) > 10 for t in v.live.values()))
    c.call("cancel", session="s", turn=2)
    until(c, v, idle)
    c.call("settings", session="s", settings={"effort": "high"})
    c.call("label", session="s", id=v.records[-1]["id"], text="here")
    nodes = c.call("tree", session="s")["nodes"]
    assert [n["type"] for n in nodes] == ["user-message", "message", "tool-result", "message", "user-message", "message-abandoned", "turn-ended"], nodes
    assert nodes[0]["text"] == "/look" and nodes[1]["calls"][0]["name"] == "read" and "nothing.txt" in nodes[1]["calls"][0]["arguments"]
    assert nodes[-1]["label"] == "here" and nodes[-1]["label-time"] and all(n["time"] for n in nodes)
    every = c.call("tree", session="s", all=True)["nodes"]
    assert {"settings", "context-opened", "turn-ended"} <= {n["type"] for n in every} and {n["id"] for n in nodes} <= {n["id"] for n in every}
    r = next(r for r in v.records if r["type"] == "user-message")
    hidden = c.call("hide", session="s", records=[r["id"]], request="h")
    c.call("send", session="s", text=script("m3", delay=0.03, words=40))
    until(c, v, lambda v: v.live)
    refused(6, c, "hide", session="s", records=[r["id"]])
    assert c.call("hide", session="s", records=[r["id"]], request="h") == hidden
    until(c, v, idle)
    refused(3, c, "hide", session="s", records=["x"])


@case
def two_data_folders_have_two_sockets(a):
    a.serve()
    c = a.client()
    c.call("create", session="s", folder=a.work)
    other = a.command("list", HOME=a.base + "/elsewhere")
    assert other.returncode == 0 and other.stdout == "", other
    assert a.command("list").stdout.startswith("s  ")


def main(only):
    failed, names = [], [n for n in CASES if not only or only in n]
    for name in names:
        a, start = Chai(), time.time()
        try:
            skipped = CASES[name](a)
            print("%s %-42s %.1f s" % ("skip " if skipped else "ok   ", name, time.time() - start), skipped or "", flush=True)
        except BaseException as e:
            failed.append(name)
            print("FAIL  %-42s %s: %s" % (name, type(e).__name__, str(e)[:900].replace("\n", " ")), flush=True)
            if os.environ.get("TRACE"):
                traceback.print_exc()
                print(a.logged()[-3000:])
        finally:
            if a.answers():
                a.command("stop", "--now")
            a.remove()
    print("%d of %d cases passed" % (len(names) - len(failed), len(names)))
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main(sys.argv[2] if len(sys.argv) > 2 else None)
