"""What Chai does at its limits and when something around it fails. faults.py [NAME ...]"""

import base64, hashlib, http.server, threading
import resource
from cases import *
from commands import Terminal

ROWS = 1500
# A picture of one dot.
DOT = base64.b64decode(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="
)


def answers(c, wait=20):
    k = c.connect(wait)
    k.ask("hello", wait=wait)
    return k


def until(ready, wait=20, what=""):
    end = time.time() + wait
    while not ready():
        assert time.time() < end, "no %s in %d s" % (what, wait)
        time.sleep(0.05)


def bad(c, kind):
    c.lib(
        "bad", BAD % ("(begin (load-shared-object #f) %s)" % KINDS[kind] if "foreign" in KINDS[kind] else KINDS[kind])
    )


def free_when_nothing_is_held():
    c = Chai("free")
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    for i in range(8):
        begin(c, k, "s%d" % i, script("said", *[[tool("bash", command="echo %d" % j)] for j in range(30)]))
    said = [k.ask("free", wait=60)["was"] for i in range(6)]
    assert said == [None] * 6, said
    c.rest(60)


def free_of_a_loop_in_a_session_s_own_task():
    c = Chai("freeloop")
    c.lib(
        "held",
        """#!chai
(plugin held)
(import (chai) (sessions))
(define %once? #t)
(advice-add! sessions:next-step
  (lambda (next s)
    (when (and %once? (equal? (sessions:id s) "victim") (eq? (car (next s)) 'ask))
      (set! %once? #f)
      (let loop () (loop)))
    (next s)))
""",
    )
    c.configure("(import (held))\n" + STAND_IN % 0.01)
    c.start()
    k = c.connect()
    begin(c, k, "victim", "hello")
    k.until(lambda: k.notices)
    # Advice runs in its caller's name.
    assert k.ask("free", wait=30)["was"] == "(sessions)"
    k.until(lambda: ended(k, "victim"), 20)
    assert c.records("victim")[-1]["body"]["why"] == "done"


def out_of_files_and_back():
    """A connection that could not be taken ends no listening."""
    c = Chai("files")
    c.configure(STAND_IN % 0)
    c.start(preexec_fn=lambda: resource.setrlimit(resource.RLIMIT_NOFILE, (200, 200)))
    k = answers(c)
    held = []
    for i in range(260):
        s = socket.socket(socket.AF_UNIX)
        s.settimeout(3)
        try:
            s.connect(c.data + "/socket")
            held.append(s)
        except OSError:
            break
    time.sleep(2)
    for s in held:
        s.close()
    time.sleep(1)
    answers(c, 20)
    begin(c, k, "a", script("x", [tool("bash", command="echo still")]))
    c.rest()
    assert [r["outcome"] for r in results(c, "a").values()] == ["done"], results(c, "a")


def sessions_leave_memory():
    c = Chai("leave")
    c.lib(
        "seen",
        """#!chai
(plugin seen)
(import (chai) (sessions) (hooks))
(hooks:add! sessions:opened
  (lambda (s)
    (call-with-port (open-file-output-port (string-append (getenv "HOME") "/opened") (file-options no-fail no-truncate append)
                      (buffer-mode block) (native-transcoder))
      (lambda (out) (put-string out (string-append (sessions:id s) "\\n"))))))
""",
    )
    c.configure("(import (seen))\n(options:set! sessions:seconds-kept 1)\n" + STAND_IN % 0)
    c.start()
    k = c.connect()
    opened = lambda: read(c.home + "/opened").split() if os.path.exists(c.home + "/opened") else []
    k.ask("create", session="watched", about=about(c))
    k.ask("watch", session="watched")
    for s in ("a", "parent"):
        k.ask("create", session=s, about=about(c))
    k.ask("send", session="a", id="1", text="hello")
    k.ask(
        "send",
        session="parent",
        id="1",
        text=script("x", [tool("subagent", task=script("y", [tool("bash", command="sleep 3")]))]),
    )
    until(lambda: not c.busy() and len(c.records("parent")) > 8, 30, "rest")
    time.sleep(4)
    before = opened()
    for s in ("watched", "a", "parent"):
        k.ask("state", session=s)
    after = opened()[len(before) :]
    assert sorted(after) == ["a", "parent"], (before, after)
    k.ask("send", session="a", id="2", text="again")
    c.rest()
    assert text_of(c.records("a")[-2]["body"]) == "You said: again"


def output_has_a_limit():
    c = Chai("output")
    c.configure("(options:set! tools:most-output (* 1024 1024))\n" + STAND_IN % 0)
    mount_small(c.data)
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="yes; echo after >> ran")]))
    c.rest(30)
    r = list(results(c, "a").values())[0]
    assert r["outcome"] == "failed" and "passed 1 MB" in r["text"], r
    sizes = [os.path.getsize(os.path.join(d, "output")) for d, _, fs in os.walk(c.data + "/calls") if "output" in fs]
    assert sizes and max(sizes) < 64 * 1024 * 1024, sizes
    assert not os.path.exists(c.home + "/work/ran")

    # What goes on writing after its call has its result.
    begin(c, k, "b", script("x", [tool("bash", command="yes & echo started")]))
    c.rest(30)
    assert [r["outcome"] for r in results(c, "b").values()] == ["done"], results(c, "b")
    until(lambda: not any(os.path.basename(os.readlink("/proc/%d/exe" % p)) == "yes" for p in c.processes()), 20, "end")

    # One that left the command's session is stopped at once all the same.
    # Some 100 MB a second: faster than that fills this disk before anything could look.
    writer = "setsid sh -c 'while :; do head -c 262144 /dev/zero; sleep 0.002; done' & sleep 1; echo hi"
    begin(c, k, "d", script("x", [tool("bash", command=writer)]))
    c.rest(30)
    (r,) = results(c, "d").values()
    assert r["outcome"] == "failed" and "passed 1 MB" in r["text"], r
    sizes = [os.path.getsize(os.path.join(d, "output")) for d, _, fs in os.walk(c.data + "/calls/d") if "output" in fs]
    assert max(sizes) < 64 * 1024 * 1024, sizes


def old_output_goes():
    c = Chai("old")
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="echo kept in the record")]))
    c.rest()
    c.kill()
    folders = [d for d, _, fs in os.walk(c.data + "/calls") if "output" in fs]
    old = time.time() - 31 * 24 * 3600
    for d in folders:
        os.utime(d + "/output", (old, old))
    c.start()
    answers(c)
    until(lambda: not any(os.path.exists(d + "/output") for d in folders), 30, "removal")
    assert "kept in the record" in list(results(c, "a").values())[0]["text"]


def on_the_disk_before_the_command_runs():
    """A record that a call began is synced; what says that its command ran has to be too, or a loss of power has it run
    again."""
    if sys.platform != "linux":
        return
    c = Chai("synced")
    c.configure(STAND_IN % 0)
    synced = c.home + "/synced"
    c.env.update(LD_PRELOAD=die_so(), SYNC_LOG=synced)
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="cat " + synced)]))
    c.rest()
    before = results(c, "a")["5.1"]["text"].splitlines()
    calls = c.data + "/calls"
    for folder in (c.data, calls, calls + "/a", calls + "/a/5.1", calls + "/a/5.1/1"):
        assert folder in before, (folder, before)


def a_long_session(c, name, turns):
    """Puts a session of turns into the database, as if it had been talked in."""
    db = sqlite3.connect(c.data + "/sessions.db", timeout=20)
    rows = [(name, 1, "created", "chai:created", 1, json.dumps({"folder": c.home + "/work"}))]
    for i in range(turns):
        n = 1 + 4 * i
        reply = {
            "asked": n + 2,
            "format": "stand-in",
            "vendor": "stand-in",
            "account": "none",
            "model": "stand-in",
            "served-model": "stand-in",
            "stop": "end",
            "parts": [{"type": "text", "text": "hello " * 20}],
        }
        rows += [
            (name, n + 1, "message", "k%d" % i, 1, json.dumps({"from": "user", "text": "hello " * 20})),
            (name, n + 2, "asked", None, 1, json.dumps({"takes": [n + 1], "turn": n + 2})),
            (name, n + 3, "reply", None, 1, json.dumps(reply)),
            (name, n + 4, "turn-ended", None, 1, json.dumps({"why": "done", "waits": False})),
        ]
    db.executemany("INSERT INTO record(session, n, type, key, time, body) VALUES (?, ?, ?, ?, ?, ?)", rows)
    db.execute("INSERT INTO session VALUES (?, NULL, 0, 0, 0, 1, NULL)", (name,))
    db.commit()
    db.close()
    return 1 + 4 * turns


def made(c):
    c.configure(STAND_IN % 0)
    c.start()
    answers(c)
    c.kill()


def messages_while_a_session_is_opened():
    c = Chai("opened")
    made(c)
    a_long_session(c, "big0", 12000)
    for s in range(1, 6):
        a_long_session(c, "big%d" % s, ROWS)
    c.start()
    ks = [c.connect() for i in range(6)]
    ks[0].ask("hello")
    refused, done = [], [False]

    def label(k, w, s):
        for i in range(20):
            try:
                k.ask("label", wait=100, session=s, id="x%d.%d" % (w, i), on=2, text="t")
            except RuntimeError as e:
                refused.append(str(e)[:120])

    def read_tree(k):
        while not done[0]:
            k.ask("tree", session="big0", wait=60)

    readers = [threading.Thread(target=read_tree, args=(c.connect(),)) for i in range(3)]
    [r.start() for r in readers]
    time.sleep(0.5)
    for s in range(1, 6):
        ts = [threading.Thread(target=label, args=(k, w, "big%d" % s)) for w, k in enumerate(ks)]
        [t.start() for t in ts]
        [t.join() for t in ts]
    done[0] = True
    [r.join() for r in readers]
    assert not refused, "%d refused: %s" % (len(refused), set(refused))


def client_ids_are_apart_from_chai_s_keys():
    c = Chai("ids")
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    k.ask("send", session="a", id="chai:created", text="hello")
    until(lambda: any(r["type"] == "message" for r in c.records("a")), 10, "message")
    k.ask(
        "send", session="a", id="1", text=script("x", [tool("bash", command="sleep 2; echo RESULT", background=True)])
    )
    until(lambda: any(r["type"] == "ended" for r in c.records("a")), 20, "background")
    call = [r["body"]["call"] for r in c.records("a") if r["type"] == "ended"][0]
    for id in ("end of " + call, "chai:end of " + call, "chai:task"):
        k.ask("send", session="a", id=id, text="mine " + id)
    until(
        lambda: any("RESULT" in r["body"].get("text", "") and r["type"] == "message" for r in c.records("a")),
        20,
        "news",
    )
    for i in range(20):
        k.ask("send", session="a", id="m%d" % i, text="x")
    c.rest()


def the_same_again():
    c = Chai("again")
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    begin(c, k, "a", "one")
    c.rest()
    k.ask("send", session="a", id="2", text="two")
    until(lambda: sum(r["type"] == "turn-ended" for r in c.records("a")) == 2, 20, "turn")
    end = k.ask("state", session="a")["end"]
    move = {"from": end, "to": 6}
    first = k.ask("move", session="a", id="mv", **move)
    second = k.ask("move", session="a", id="mv", **move)
    assert first["place"] == second["place"] and first["place"], (first, second)
    k.ask("send", session="a", id="3", text=script("x", [tool("bash", command="sleep 3")]))
    until(lambda: any(r["type"] == "started" for r in c.records("a")), 20, "call")
    turn = k.ask("state", session="a")["turn"]
    assert k.ask("stop", session="a", id="st", turn=turn)["stopped"]
    assert k.ask("stop", session="a", id="st", turn=turn)["stopped"]


def the_client_sends_again_what_was_not_saved():
    c = Chai("unsaved")
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    begin(c, k, "main", "one")
    c.rest()
    t = Terminal(c, "main")
    t.until("-- done")
    os.kill(c.p.pid, signal.SIGSTOP)
    time.sleep(0.3)
    t.type("the message of the user")
    time.sleep(0.5)
    c.kill()
    c.start()
    answers(c)
    t.until("You said: the message of the user")
    texts = [r["body"]["text"] for r in c.records("main") if r["type"] == "message"]
    assert texts.count("the message of the user") == 1, texts
    t.close()


STALE = """#!chai
(plugin stale)
(import (chai) (models) (tables) (ai) (only (ai conversation) make-origin) (ai reply-builder)
        (only (ai request) request-messages request-on-event))
(define usleep (begin (load-shared-object #f) (foreign-procedure __collect_safe "usleep" (unsigned) int)))
(define (%answer request)
  (define builder (make-reply-builder (make-origin 'stale "stale" "none" "stale") (request-on-event request)))
  (define old? (= (length (request-messages request)) 1))
  (begin-text! builder 0)
  ;; Deaf to a stop, as a vendor's own code can be.
  (do ([i 0 (+ i 1)]) ((= i (if old? 12 8)))
    (usleep (if old? 900000 200000))
    (append-part! builder 0 (if old? "OLD " "new ")))
  (set-stop! builder 'end "stop")
  (finish-reply! builder))
(define %provider (make-provider "stale" %answer))
(tables:set! models:providers "stale" (lambda () %provider))
"""


def a_late_piece_is_not_shown():
    c = Chai("stale")
    c.lib("stale", STALE)
    c.configure('(import (stale))\n(options:set! models:model "stale/stale")\n')
    c.start()
    k = c.connect()
    shown = []
    k.log = lambda m: shown.append(m["live"]) if "live" in m else None
    begin(c, k, "a", "old")
    time.sleep(1.2)
    turn = k.ask("state", session="a")["turn"]
    k.ask("stop", session="a", id="s", turn=turn)
    k.ask("send", session="a", id="n", text="new")
    until(lambda: any("new" in piece for piece in shown), 20, "new reply")
    first = [i for i, piece in enumerate(shown) if "new" in piece][0]
    time.sleep(3)
    assert not any("OLD" in piece for piece in shown[first:]), shown


def time_asleep_does_not_count():
    c = Chai("asleep")
    c.configure("(options:set! bash:seconds 4)\n" + STAND_IN % 0)
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="echo $$ > ../shell; sleep 2; echo awake")]))
    until(lambda: os.path.exists(c.home + "/shell") and read(c.home + "/shell").strip(), 20, "command")
    group = os.getpgid(int(read(c.home + "/shell")))
    time.sleep(0.5)
    # As a computer that sleeps: neither Chai nor the command goes on.
    os.kill(c.p.pid, signal.SIGSTOP)
    os.killpg(group, signal.SIGSTOP)
    time.sleep(8)
    os.killpg(group, signal.SIGCONT)
    os.kill(c.p.pid, signal.SIGCONT)
    c.rest(30)
    r = list(results(c, "a").values())[0]
    assert r["outcome"] == "done" and "awake" in r["text"], r


def long_names():
    c = Chai("names")
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    try:
        k.ask("create", session="会議" * 50, about=about(c))
        raise AssertionError("a name of 300 bytes was taken")
    except RuntimeError as e:
        assert "cannot name a session" in str(e), e
    name = "会議" * 24
    begin(c, k, name, script("x", [tool("subagent", task=script("y", [tool("bash", command="echo hi")]))]))
    c.rest()
    child = [s for s in c.sessions() if s != name][0]
    assert [r["outcome"] for r in results(c, child).values()] == ["done"], results(c, child)


def copying_a_long_session():
    c = Chai("copy")
    made(c)
    n = a_long_session(c, "long", 12500)
    c.start()
    k = answers(c)
    other = c.connect()
    k.ask("create", session="small", about=about(c))
    began = time.time()
    k.ask("state", session="long", wait=100)
    opened = time.time() - began
    worst, done = [0], [False]

    def send():
        i = 0
        while not done[0]:
            t = time.time()
            other.ask("label", session="small", id="p%d" % i, on=1, text="t", wait=300)
            worst[0] = max(worst[0], time.time() - t)
            i += 1
            time.sleep(0.01)

    sender = threading.Thread(target=send)
    sender.start()
    time.sleep(0.3)
    worst[0] = 0
    k.ask("fork", session="long", at=n, new="copy", wait=300)
    done[0] = True
    sender.join()
    assert c.rows("SELECT count(*) FROM record WHERE session = 'copy'")[0][0] > 50000
    print("   the longest wait of another session was %.2f s; opening the session took %.2f s" % (worst[0], opened))
    # Against what reading it takes on this machine, which grows with its length and not with the square of that.
    assert worst[0] < 6 * opened + 0.3, "another session waited %.2f s, and it is read in %.2f s" % (worst[0], opened)
    times = c.rows("SELECT time, copied FROM record WHERE session = 'copy' AND n = 2")[0]
    assert times[0] == 1 and times[1] > 10**12, times


PRICED = """#!chai
(plugin priced)
(import (chai) (models) (tables) (tools) (sessions) (ai) (only (ai conversation) make-origin make-usage) (ai reply-builder)
        (only (ai request) request-messages request-on-event request-model))
;; A vendor by the name of one whose prices are known. It reads a picture, then says what it was shown.
(define (%answer request)
  (define builder
    (make-reply-builder (make-origin 'priced "anthropic" "none" (request-model request)) (request-on-event request)))
  (define first? (= (length (request-messages request)) 1))
  (begin-reasoning! builder 0)
  (append-part! builder 0 "thought")
  (set-part-data! builder 0 '(("signature" . "as it came")))
  (end-part! builder 0)
  (begin-text! builder 1)
  (append-part! builder 1 (if first? "first" "then"))
  (end-part! builder 1)
  (when first?
    (begin-tool-call! builder 2 "call-1" "read")
    (append-part! builder 2 "{\\"path\\": \\"dot.png\\"}")
    (end-part! builder 2)
    (begin-tool-call! builder 3 "call-2" "structured")
    (append-part! builder 3 "{}")
    (end-part! builder 3))
  (set-stop! builder (if first? 'tool-calls 'end) "stop")
  (set-usage! builder (make-usage 10 20 30 5 3 '()))
  (finish-reply! builder))
(define %provider (make-provider "anthropic" %answer))
(tables:set! models:providers "anthropic" (lambda () %provider))
(tools:add! "structured" "x" '()
  (lambda (call)
    (sessions:note! (sessions:id (tools:call-session call)) "priced:note" 'priced '(("seen" . #t)))
    (tools:make-outcome "done" "said" '() '(("lines" . 3)))))
"""


def what_a_record_keeps():
    c = Chai("records")
    c.lib("priced", PRICED)
    c.configure('(import (priced))\n(options:set! models:model "anthropic/claude-haiku-5-5")\n')
    with open(c.home + "/work/dot.png", "wb") as f:
        f.write(DOT)
    c.start()
    k = c.connect()
    begin(c, k, "a", "look")
    c.rest()
    records = c.records("a")
    reply = [r["body"] for r in records if r["type"] == "reply"][0]
    assert [p["type"] for p in reply["parts"]] == ["reasoning", "text", "tool-call", "tool-call"], reply
    assert reply["parts"][0]["vendor-data"] == {"signature": "as it came"}, reply
    assert (reply["vendor"], reply["model"], reply["tokens"]) == ("anthropic", "claude-haiku-5-5", 65), reply
    usage = {k: reply["usage"][k] for k in ("uncached", "cache-read", "cache-write", "output", "reasoning")}
    assert usage == {"uncached": 10, "cache-read": 20, "cache-write": 30, "output": 5, "reasoning": 3}, reply
    assert reply["price"]["input"] > 0 and reply["price"]["output"] > 0, reply
    ended_by = {r["body"]["call"]: r["body"] for r in records if r["type"] == "ended"}
    picture, structured = ended_by["5.1"], ended_by["5.2"]
    (image,) = picture["images"]
    name = hashlib.sha256(DOT).hexdigest() + ".png"
    assert image == {"type": "image/png", "file": name}, image
    with open(c.data + "/pictures/" + name, "rb") as f:
        assert f.read() == DOT
    assert structured["data"] == {"lines": 3} and structured["text"] == "said", structured
    note = [r for r in records if r["type"] == "note"][0]
    assert note["body"] == {"plugin": "priced", "data": {"seen": True}}, note
    # Without the plugin the session goes on, and the record stays.
    c.kill()
    c.configure('(options:set! models:model "stand-in/stand-in")\n' + STAND_IN % 0)
    c.start()
    k = answers(c)
    k.ask("send", session="a", id="2", text="again")
    c.rest()
    assert c.records("a")[-1]["body"]["why"] == "done" and note in c.records("a"), c.records("a")[-3:]
    k.ask("fork", session="a", at=c.records("a")[-1]["n"], new="b")
    copied = [r for r in c.records("b") if r["type"] == "note"]
    assert copied and copied[0]["body"] == note["body"], copied
    first, copy = c.rows("SELECT time, copied FROM record WHERE session = 'b' AND n = 2")[0]
    assert first == records[1]["time"] and copy > first, (first, copy)


def locks_as_on_nfs():
    if sys.platform != "linux":
        return
    c = Chai("nfs")
    c.configure(STAND_IN % 0)
    c.env.update(LD_PRELOAD=die_so(), FLOCK_AS_NFS="1")
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="kill -KILL 0")]))
    c.rest(20)
    assert "killed before its end" in list(results(c, "a").values())[0]["text"], results(c, "a")


### A disk of a few megabytes, in a user's own namespace.

GUARD = """#!chai
(plugin guard)
(import (chai) (tools))
(advice-add! tools:run (lambda (next call) (next call)))
"""


def fill(c):
    try:
        with open(c.data + "/fill", "ab", 0) as f:
            while True:
                f.write(b"x" * 4096)
    except OSError:
        pass


def a_result_is_kept_on_a_full_disk():
    c = Chai("fullresult")
    c.lib("guard", GUARD)
    c.configure("(import (guard))\n" + STAND_IN % 0)
    mount_small(c.data, "4m")
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="echo THE RESULT; sleep 2; echo ran >> ran")]))
    until(lambda: any(r["type"] == "started" for r in c.records("a")), 20, "call")
    time.sleep(0.5)
    fill(c)
    time.sleep(3)
    os.remove(c.data + "/fill")
    c.rest(30)
    r = list(results(c, "a").values())[0]
    assert r["outcome"] == "done" and "THE RESULT" in r["text"], r
    assert read(c.home + "/work/ran").split() == ["ran"]


def chai_listens_on_a_full_disk():
    c = Chai("fulllisten")
    c.configure(STAND_IN % 0)
    mount_small(c.data, "4m")
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="sleep 3")]))
    until(lambda: any(r["type"] == "started" for r in c.records("a")), 20, "call")
    c.kill()
    fill(c)
    c.start()
    k = c.connect()
    k.ask("hello", wait=15)
    until(lambda: any("disk" in t for _, t in k.notices), 20, "word of the full disk")
    os.remove(c.data + "/fill")
    c.rest(30)


### What the second review found.


def slow_disk(c, ms, files=False, **more):
    """Has each sync of a folder, and with FILES of a file too, take so long."""
    c.env.update(LD_PRELOAD=die_so(), SYNC_MS=str(ms), **more)
    if files:
        c.env["SYNC_FILES"] = "1"


def made_and_stopped(c, extra=""):
    """A Chai that has set itself up, so that what is done to its environment next does not slow that."""
    c.configure(extra + STAND_IN % 0)
    c.start()
    answers(c)
    c.kill()


def beside(c, name):
    """The temporary files that a change left or has under way beside NAME."""
    return [f for f in os.listdir(c.home + "/work") if f.startswith(name + ".chai-")]


def what_the_user_saves_during_an_edit_wins():
    if sys.platform != "linux":
        return
    c = Chai("edited")
    made_and_stopped(c)
    slow_disk(c, 400, files=True)
    c.start()
    k = answers(c, 60)
    edit = tool("edit", path="f", edits=[{"oldText": "one", "newText": "two"}])
    write_it = tool("write", path="g", content="of the agent\n")
    for name, call, how in [("f", edit, "in place"), ("f", edit, "replaced"), ("g", write_it, "in place")]:
        path = c.home + "/work/" + name
        write(path, "one\n")
        session = "%s-%s" % (name, how[0])
        begin(c, k, session, script("x", [tool("read", path=name)], [call]))
        until(lambda: beside(c, name), 60, "temporary file")
        if how == "replaced":
            write(path + ".new", "one\nthe user's\n")
            os.rename(path + ".new", path)
        else:
            with open(path, "a") as f:
                f.write("the user's\n")
        c.rest(60)
        r = list(results(c, session).values())[-1]
        assert r["outcome"] == "failed" and "was changed while this was made" in r["text"], (name, how, r)
        assert read(path) == "one\nthe user's\n" and not beside(c, name), (how, read(path), beside(c, name))


def what_an_editor_writes_into_the_old_file_wins():
    """One that writes into the file itself, and had it open when the edit took its place."""
    if sys.platform != "linux":
        return
    c = Chai("opened-before")
    made_and_stopped(c)
    path = c.home + "/work/f"
    write(path, "one\n")
    c.env.update(LD_PRELOAD=die_so(), RENAME_MS="1000")
    c.start()
    k = answers(c)
    edit = tool("edit", path="f", edits=[{"oldText": "one", "newText": "two"}])
    with open(path, "a") as editor:
        before = os.fstat(editor.fileno()).st_ino
        begin(c, k, "a", script("x", [tool("read", path="f")], [edit]))
        until(lambda: os.stat(path).st_ino != before, 20, "rename")
        editor.write("the user's\n")
    c.rest(30)
    r = list(results(c, "a").values())[-1]
    assert r["outcome"] == "failed" and "was changed while this was made" in r["text"], r
    assert read(path) == "one\nthe user's\n", read(path)


def leftovers_of_a_change_are_removed():
    if sys.platform != "linux":
        return
    c = Chai("cut")
    made_and_stopped(c)
    write(c.home + "/work/f", "one\n")
    slow_disk(c, 1500, files=True)
    c.start()
    k = answers(c, 60)
    begin(c, k, "a", script("x", [tool("edit", path="f", edits=[{"oldText": "one", "newText": "two"}])]))
    until(lambda: beside(c, "f"), 60, "temporary file")
    c.kill()
    c.env.pop("SYNC_MS")
    c.start()
    answers(c)
    c.rest()
    assert not beside(c, "f") and read(c.home + "/work/f") in ("one\n", "two\n"), os.listdir(c.home + "/work")


def a_note_cut_short_does_no_harm():
    """What a Chai leaves that ends while it writes down what it is about to do."""
    if sys.platform != "linux":
        return
    c = Chai("torn")
    made_and_stopped(c)
    path = c.home + "/work/f"
    write(path, "one\n")
    slow_disk(c, 1500, files=True)
    c.start()
    k = answers(c, 60)
    begin(c, k, "a", script("x", [tool("edit", path="f", edits=[{"oldText": "one", "newText": "two"}])]))
    intents = lambda: [d + "/intent" for d, _, fs in os.walk(c.data + "/calls") if "intent" in fs]
    until(intents, 60, "note")
    c.kill()
    c.env.pop("SYNC_MS")
    write(intents()[0], "")
    # The note of the temporary file, cut off where it names the file itself.
    (note,) = os.listdir(c.data + "/temporaries")
    write(c.data + "/temporaries/" + note, path)
    c.start()
    answers(c)
    c.rest()
    assert read(path) == "two\n", read(path)
    assert [r["outcome"] for r in results(c, "a").values()] == ["done"], results(c, "a")


def a_write_that_is_refused():
    c = Chai("refused")
    made_and_stopped(c)
    w = c.home + "/work/"
    write(w + "ro", "keep\n")
    os.chmod(w + "ro", 0o444)
    os.symlink("../nowhere", w + "dangling")
    c.start()
    k = answers(c)
    begin(c, k, "a", script("x", *[[tool("write", path=p, content="new\n")] for p in ("ro", "dangling")]))
    c.rest()
    ro, dangling = results(c, "a").values()
    assert ro["outcome"] == "failed" and "read-only" in ro["text"], ro
    assert dangling["outcome"] == "failed" and "a link to a file that is not there" in dangling["text"], dangling
    assert read(w + "ro") == "keep\n" and os.stat(w + "ro").st_mode & 0o777 == 0o444
    assert os.path.islink(w + "dangling") and not os.path.exists(c.home + "/nowhere")


def a_write_that_is_refused_to_root_too():
    """Run where the user is root, whom no mode keeps from writing."""
    a_write_that_is_refused()


def a_sync_holds_no_other_up():
    if sys.platform != "linux":
        return
    c = Chai("slow")
    made_and_stopped(c)
    slow_disk(c, 2000)
    c.configure(STAND_IN % 0.02)
    c.start()
    k, other = c.connect(60), c.connect(60)
    other.ask("hello", wait=60)
    # One that talks makes work for the collector, which waits for every thread that is not in a call it knows to wait.
    begin(c, k, "talks", " ".join("w%d" % i for i in range(1500)))
    for i in range(6):
        begin(c, k, "a%d" % i, script("x", *[[tool("bash", command="echo ran")]] * 2))
    worst, began = 0, time.time()
    while time.time() - began < 8:
        t = time.time()
        other.ask("list", wait=60)
        worst = max(worst, time.time() - t)
        time.sleep(0.01)
    assert worst < 1.5, "another client waited %.2f s" % worst


def a_command_runs_only_when_told_to():
    if sys.platform != "linux":
        return
    c = Chai("told")
    made_and_stopped(c)
    slow_disk(c, 1500)
    c.start()
    k = answers(c, 60)
    begin(c, k, "a", script("x", [tool("bash", command="echo ran >> ran")]))
    until(lambda: any("claim" in d + f for d, _, fs in os.walk(c.data + "/calls") for f in fs), 60, "claim")
    # Chai ends before it has said that it may run.
    c.kill()
    time.sleep(1)
    assert not os.path.exists(c.home + "/work/ran"), "it ran when Chai ended"
    c.env.pop("SYNC_MS")
    c.start()
    answers(c)
    c.rest()
    assert read(c.home + "/work/ran").split() == ["ran"]
    assert [r["outcome"] for r in results(c, "a").values()] == ["done"], results(c, "a")


def folders_that_cannot_be_synced():
    if sys.platform != "linux":
        return
    c = Chai("nosync")
    made_and_stopped(c)
    c.env.update(LD_PRELOAD=die_so(), SYNC_NO_FOLDERS="1")
    c.start()
    k = answers(c)
    begin(c, k, "a", script("x", [tool("bash", command="echo ran >> ran"), tool("write", path="w", content="hello")]))
    c.rest()
    assert [r["outcome"] for r in results(c, "a").values()] == ["done", "done"], results(c, "a")
    assert read(c.home + "/work/ran") == "ran\n" and read(c.home + "/work/w") == "hello"
    assert c.errors().count("cannot be synced") == 1, c.errors()


def a_search_has_the_limit_of_output():
    c = Chai("grep")
    c.configure("(options:set! tools:most-output (* 1024 1024))\n" + STAND_IN % 0)
    with open(c.home + "/work/big", "w") as f:
        for i in range(100):
            f.write(("line %d " % i + "y" * 100 + "\n") * 2000)
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("grep", pattern="y", limit=5)]))
    c.rest()
    (r,) = results(c, "a").values()
    assert r["outcome"] == "failed" and "passed 1048576 bytes" in r["text"], r
    assert not [f for _, _, fs in os.walk(c.data + "/calls") for f in fs if f == "found"], "what git wrote is kept"


def a_message_to_a_session_that_is_leaving_memory():
    c = Chai("evict")
    c.lib(
        "wide",
        """#!chai
(plugin wide)
(import (chai) (sessions))
;; The gap between the look at an idle session and its leaving, held open and marked.
(define (%now) (let ([t (current-time 'time-monotonic)]) (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))
(advice-add! sessions:kept?
  (lambda (next s)
    (let ([kept (next s)])
      (call-with-port (open-file-output-port (string-append (getenv "HOME") "/looked") (file-options no-fail))
        values)
      (let ([end (+ (%now) 500)]) (let wait () (when (< (%now) end) (wait))))
      kept)))
""",
    )
    c.configure("(import (wide))\n(options:set! sessions:seconds-kept 1/1000)\n" + STAND_IN % 0)
    c.start()
    k = c.connect()
    # Not watched, which would keep it.
    k.ask("create", session="a", about=about(c))
    k.ask("send", session="a", id="1", text="hello")
    until(lambda: any(r["type"] == "turn-ended" for r in c.records("a")), 20, "answer")
    if os.path.exists(c.home + "/looked"):
        os.remove(c.home + "/looked")
    until(lambda: os.path.exists(c.home + "/looked"), 20, "look")
    k.ask("send", session="a", id="2", text="again")
    until(lambda: sum(r["type"] == "turn-ended" for r in c.records("a")) == 2, 20, "answer")


def cgroup_to_be_had():
    """Whether this process may make control groups, as a Chai that it starts then may."""
    try:
        own = [l for l in read("/proc/self/cgroup").splitlines() if l.startswith("0::")][0][3:]
        path = "/sys/fs/cgroup%s/chai-test-%d" % (own, os.getpid())
        os.mkdir(path)
        os.rmdir(path)
        return True
    except (OSError, IndexError):
        return False


def what_a_command_leaves_is_stopped():
    if sys.platform != "linux":
        return
    c = Chai("left")
    c.configure("(options:set! tools:most-output (* 1024 1024))\n" + STAND_IN % 0)
    c.start()
    k = c.connect()
    left = [
        "echo one; sleep 100 &",
        "set -m; sleep 101 > /dev/null 2>&1 & echo two",
        "setsid sh -c 'while :; do echo y; sleep 0.1; done' & sleep 0.3; echo three",
    ]
    if cgroup_to_be_had():
        left.append("setsid sleep 102 > /dev/null 2>&1 & echo four")
    for i, command in enumerate(left):
        begin(c, k, "s%d" % i, script("x", [tool("bash", command=command)]))
    c.rest(30)

    def running():
        found = []
        for pid in c.processes():
            try:
                found.append(os.path.basename(os.readlink("/proc/%d/exe" % pid)))
            except OSError:
                pass
        return [name for name in found if name != "chai"]

    for i, command in enumerate(left):
        (r,) = results(c, "s%d" % i).values()
        assert "What the command left running was stopped" in r["text"], (command, r["text"][-600:])
    until(lambda: not running(), 10, "end of %s" % running())
    assert os.path.getsize(c.data + "/calls/s2/5.1/1/output") < 100 * 1024 * 1024


def the_keys_cannot_be_read():
    if sys.platform != "linux" or os.geteuid() == 0:
        return
    c = Chai("keys")
    c.env["ANTHROPIC_API_KEY"] = "sk-test-THEKEY-0123"
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    # The runner's parent is Chai.
    command = (
        "cat /proc/$(ps -o ppid= -p $PPID | tr -d ' ')/environ | tr '\\0' '\\n' | grep -c THEKEY; env | grep -c THEKEY"
    )
    begin(c, k, "a", script("x", [tool("bash", command=command)]))
    c.rest()
    (r,) = results(c, "a").values()
    assert "Permission denied" in r["text"] and "\n0\n0\n" in r["text"], r


def lost_output_is_said():
    c = Chai("lost")
    c.configure(STAND_IN % 0)
    mount_small(c.data, "4m")
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="sleep 2; echo LOST")]))
    until(lambda: any(r["type"] == "started" for r in c.records("a")), 20, "call")
    time.sleep(0.5)
    fill(c)
    time.sleep(3)
    os.remove(c.data + "/fill")
    c.rest(30)
    (r,) = results(c, "a").values()
    assert "LOST\n" not in r["text"] and "The disk was full while this ran" in r["text"], r


class Vendor:
    """A server that speaks as Anthropic's does; REPLY gets the handler and the number of the request."""

    def __init__(self, reply, port=0):
        self.asked = []
        outer = self

        class Handler(http.server.BaseHTTPRequestHandler):
            def do_POST(h):
                outer.asked.append(json.loads(h.rfile.read(int(h.headers["content-length"]))))
                reply(h, len(outer.asked))

            def log_message(*a):
                pass

        self.server = http.server.ThreadingHTTPServer(("127.0.0.1", port), Handler)
        self.server.daemon_threads = True
        threading.Thread(target=self.server.serve_forever, daemon=True).start()
        self.port = self.server.server_port


def streamed(h, text, whole=True):
    message = {
        "id": "m",
        "type": "message",
        "role": "assistant",
        "model": "claude-haiku-5-5",
        "content": [],
        "stop_reason": None,
        "usage": {"input_tokens": 1000, "output_tokens": 1},
    }
    events = [
        {"type": "message_start", "message": message},
        {"type": "content_block_start", "index": 0, "content_block": {"type": "text", "text": ""}},
        {"type": "content_block_delta", "index": 0, "delta": {"type": "text_delta", "text": text}},
    ]
    if whole:
        events += [
            {"type": "content_block_stop", "index": 0},
            {"type": "message_delta", "delta": {"stop_reason": "end_turn"}, "usage": {"output_tokens": 50}},
            {"type": "message_stop"},
        ]
    h.send_response(200)
    h.send_header("content-type", "text/event-stream")
    h.end_headers()
    for e in events:
        h.wfile.write(("event: %s\ndata: %s\n\n" % (e["type"], json.dumps(e))).encode())
        h.wfile.flush()
    if not whole:
        h.close_connection = True


def with_vendor(name, port, extra=""):
    c = Chai(name)
    c.env["MY_KEY"] = "sk-test"
    c.configure(
        '(import (anthropic))\n(options:set! models:model "anthropic/claude-haiku-5-5")\n'
        '(options:set! anthropic:url "http://127.0.0.1:%d")\n'
        '(options:set! anthropic:key \'(variable "MY_KEY"))\n%s' % (port, extra)
    )
    c.start()
    return c


def what_each_try_took_is_recorded():
    vendor = Vendor(lambda h, n: streamed(h, "half of try %d " % n, False) if n <= 2 else streamed(h, "whole"))
    c = with_vendor("tries", vendor.port, '(options:set! models:effort "low")\n')
    k = c.connect()
    begin(c, k, "a", "hi")
    c.rest(60)
    records = c.records("a")
    tried = [r["body"] for r in records if r["type"] == "tried"]
    assert [text_of(t) for t in tried] == ["half of try 1 ", "half of try 2 "], tried
    (reply,) = [r["body"] for r in records if r["type"] == "reply"]
    for t in tried + [reply]:
        assert (t["model"], t["effort"], t["asked"]) == ("claude-haiku-5-5", "low", 3), t
        assert t["tokens"] > 0 and t["cost"] > 0, t
    state = k.ask("state", session="a")
    assert (
        state["spent"] == sum(t["tokens"] for t in tried + [reply])
        and abs(state["cost"] - sum(t["cost"] for t in tried + [reply])) < 1e-9
    ), (state, tried)


def what_the_model_was_told_is_kept():
    c = Chai("toldof")
    c.configure(STAND_IN % 0)
    write(c.home + "/work/AGENTS.md", "Be brief.\n")
    c.start()
    k = c.connect()
    begin(c, k, "a", "one")
    c.rest()
    k.ask("send", session="a", id="2", text="two")
    until(lambda: sum(r["type"] == "turn-ended" for r in c.records("a")) == 2, 20, "turn")
    write(c.home + "/work/AGENTS.md", "Be long.\n")
    k.ask("send", session="a", id="3", text="three")
    until(lambda: sum(r["type"] == "turn-ended" for r in c.records("a")) == 3, 20, "turn")
    told = [r["body"] for r in c.records("a") if r["type"] == "told"]
    assert len(told) == 2 and told[0]["tools"] == told[1]["tools"], told
    part = lambda name: read(c.data + "/told/" + name)
    texts = [[part(f) for f in t["system"]] for t in told]
    assert "Be brief." in "".join(texts[0]) and "Be long." in "".join(texts[1]), texts
    tools = json.loads(part(told[0]["tools"]))
    assert {"bash", "edit"} <= {t["name"] for t in tools}, tools
    k.ask("fork", session="a", at=c.records("a")[-1]["n"], new="b")
    assert [r["body"] for r in c.records("b") if r["type"] == "told"] == told


def what_ended_has_an_outcome():
    c = Chai("ended")
    c.configure(STAND_IN % 0)
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="sleep 0.3; exit 3", background=True)]))
    begin(c, k, "p", script("y", [tool("subagent", task="hello")]))
    c.rest(30)
    ended = lambda s: [r["body"] for r in c.records(s) if r["type"] == "message" and "call" in r["body"]]
    (command,) = ended("a")
    assert command["outcome"] == "failed" and command["data"] == {"exit-status": 3}, command
    (agent,) = ended("p")
    assert agent["outcome"] == "done", agent
    # A field that a later Chai adds is passed over, and what has it goes on.
    c.kill()
    db = sqlite3.connect(c.data + "/sessions.db")
    body = json.loads(db.execute("SELECT body FROM record WHERE session = 'a' AND n = 2").fetchone()[0])
    body["added-later"] = True
    db.execute("UPDATE record SET body = ? WHERE session = 'a' AND n = 2", (json.dumps(body),))
    db.commit()
    db.close()
    c.start()
    k = answers(c)
    k.ask("send", session="a", id="again", text="again")
    c.rest()
    assert c.records("a")[-1]["body"]["why"] == "done"


def a_network_that_is_away():
    probe = socket.socket()
    probe.bind(("127.0.0.1", 0))
    port = probe.getsockname()[1]
    probe.close()
    c = with_vendor("away", port)
    k = c.connect()
    begin(c, k, "a", "hi")
    until(lambda: any("network is away" in t for _, t in k.notices), 30, "notice")
    began = time.time()
    k.ask("stop", session="a", id="s", turn=k.ask("state", session="a")["turn"])
    c.rest(10)
    assert time.time() - began < 3 and c.records("a")[-1]["body"]["why"] == "stopped", c.records("a")[-3:]
    k.ask("send", session="a", id="2", text="again")
    time.sleep(4)
    Vendor(lambda h, n: streamed(h, "here"), port)
    c.rest(40)
    assert c.records("a")[-1]["body"]["why"] == "done" and text_of(c.records("a")[-2]["body"]) == "here"


# Each of these fills its file system, or writes to it without end.
FULL = [
    a_result_is_kept_on_a_full_disk,
    chai_listens_on_a_full_disk,
    output_has_a_limit,
    lost_output_is_said,
    a_write_that_is_refused_to_root_too,
]

CASES = [
    free_when_nothing_is_held,
    free_of_a_loop_in_a_session_s_own_task,
    out_of_files_and_back,
    sessions_leave_memory,
    old_output_goes,
    *[on_a_small_disk(__file__, case) for case in FULL],
    on_the_disk_before_the_command_runs,
    messages_while_a_session_is_opened,
    client_ids_are_apart_from_chai_s_keys,
    the_same_again,
    the_client_sends_again_what_was_not_saved,
    a_late_piece_is_not_shown,
    time_asleep_does_not_count,
    long_names,
    copying_a_long_session,
    locks_as_on_nfs,
    what_a_record_keeps,
    what_the_user_saves_during_an_edit_wins,
    what_an_editor_writes_into_the_old_file_wins,
    leftovers_of_a_change_are_removed,
    a_note_cut_short_does_no_harm,
    a_write_that_is_refused,
    a_sync_holds_no_other_up,
    a_command_runs_only_when_told_to,
    folders_that_cannot_be_synced,
    a_search_has_the_limit_of_output,
    a_message_to_a_session_that_is_leaving_memory,
    what_a_command_leaves_is_stopped,
    the_keys_cannot_be_read,
    what_each_try_took_is_recorded,
    what_the_model_was_told_is_kept,
    what_ended_has_an_outcome,
    a_network_that_is_away,
]

if __name__ == "__main__":
    if sys.argv[1:2] == ["--inside"]:
        # The home is made again inside, so that nothing of the outside's is on the small disk.
        inside = [case for case in FULL if case.__name__ == sys.argv[2]]
        sys.argv = sys.argv[:1]
        run(inside)
    else:
        run(CASES)
