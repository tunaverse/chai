"""The tree, making room, asking the user, and what stop and restart mean. tree_cases.py [NAME ...]"""

from cases import *
from branch import Tree, against_log


def number(c, s, type, i=-1, **body):
    return [r["n"] for r in c.records(s) if r["type"] == type and all(r["body"].get(k) == v for k, v in body.items())][
        i
    ]


def said(c, s, text):
    return [r["n"] for r in c.records(s) if r["type"] == "message" and text in r["body"]["text"]][0]


KEY = [0]


def do(k, what, s, **fields):
    KEY[0] += 1
    return k.ask(what, session=s, id=fields.pop("id", "k%d" % KEY[0]), **fields)


def talk(c, k, s, text, wait=20):
    n = sum(r["type"] == "turn-ended" for r in c.records(s))
    do(k, "send", s, text=text)
    end = time.time() + wait
    while sum(r["type"] == "turn-ended" for r in c.records(s)) <= n:
        assert time.time() < end, "no turn ended"
        time.sleep(0.01)
    c.rest()


def logged(name, extra=""):
    c = Chai(name, extra)
    c.log = c.home + "/work/requests"
    c.configure(extra + "\n(options:set! stand-in:log %s)\n" % json.dumps(c.log))
    return c


def last_request(c, s):
    return [json.loads(l) for l in open(c.log) if json.loads(l)["session"] == s][-1]["messages"]


def texts(messages):
    return [m["text"] for m in messages]


def the_tree():
    c = logged("tree").start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    for t in ("one", "two", "three"):
        talk(c, k, "a", t)
    spent = k.ask("state", session="a")["spent"]
    before = len(c.records("a"))
    # Back to before "two", which comes back to be changed.
    end = k.ask("state", session="a")["end"]
    m = do(k, "move", "a", **{"from": end, "to": said(c, "a", "two")}, id="move1")
    assert m["messages"] == ["two"]
    assert k.ask("state", session="a")["spent"] == spent
    do(k, "move", "a", **{"from": end, "to": said(c, "a", "two")}, id="move1")  # sent once more
    assert [r["type"] for r in c.records("a")].count("moved") == 1
    talk(c, k, "a", "two changed")
    assert texts(last_request(c, "a")) == ["one", "You said: one", "two changed"], last_request(c, "a")
    assert len(c.records("a")) > before and [r["n"] for r in c.records("a")] == list(range(1, len(c.records("a")) + 1))
    assert k.ask("state", session="a")["spent"] > spent
    # To the other branch again, by a label that outlives a restart.
    three = [r["n"] for r in c.records("a") if r["type"] == "reply" and text_of(r["body"]) == "You said: three"][0]
    do(k, "label", "a", on=three, text="the old way")
    c.kill()
    c.start()
    k = c.connect()
    assert k.ask("state", session="a")["labels"] == [{"on": three, "text": "the old way"}]
    end = k.ask("state", session="a")["end"]
    do(k, "move", "a", **{"from": end, "to": three})
    talk(c, k, "a", "four")
    assert texts(last_request(c, "a")) == [
        "one",
        "You said: one",
        "two",
        "You said: two",
        "three",
        "You said: three",
        "four",
    ], last_request(c, "a")
    # A move from an end that is no more is refused.
    try:
        do(k, "move", "a", **{"from": end, "to": three})
        raise AssertionError("it moved")
    except RuntimeError as e:
        assert "gone on" in str(e)
    # The tree as a client sees it is the one of the records.
    nodes = {n: up for n, up in k.ask("tree", session="a")["nodes"]}
    assert nodes == Tree(c.records("a")).up
    # A copy from a place on the branch that was left.
    f = do(k, "fork", "a", at=said(c, "a", "two changed"), new="copy")
    assert f["messages"] == ["two changed"]
    do(k, "fork", "a", at=said(c, "a", "two changed"), new="copy")
    talk(c, k, "copy", "two in the copy")
    r = last_request(c, "copy")
    assert (
        texts(r)[:2] == ["one", "You said: one"]
        and texts(r)[3:] == ["two in the copy"]
        and "copy of another" in texts(r)[2]
    ), texts(r)
    assert not any("two changed" in json.dumps(x["body"]) for x in c.records("copy"))
    print("   %d requests are those of their branches" % (against_log(c.records, c.log)))
    c.kill()


def what_follows_no_branch():
    c = logged("follows").start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    talk(c, k, "a", "one")
    talk_ = script(
        "begun", [tool("bash", command="sleep 1; echo late news", background=True), tool("bash", command="touch file")]
    )
    do(k, "send", "a", text=talk_)
    while not [r for r in c.records("a") if r["type"] == "turn-ended"][1:]:
        time.sleep(0.01)
    begun = number(c, "a", "turn-ended")
    do(k, "move", "a", **{"from": k.ask("state", session="a")["end"], "to": said(c, "a", "late news")})
    c.rest()
    # Its end has come, and waits as the user has said nothing here.
    st = k.ask("state", session="a")
    assert st["step"] == "rest" and len(st["inbox"]) == 1 and st["background"] == [], st
    talk(c, k, "a", "instead")
    r = last_request(c, "a")
    assert "were not changed back" in texts(r)[2], r
    news = [t for t in texts(r) if "late news" in t]
    assert len(news) == 1 and "went back from" in news[0] and "sleep 1" in news[0], r
    # On the branch that began it, it is told there too, once, and as its own.
    do(k, "move", "a", **{"from": k.ask("state", session="a")["end"], "to": begun})
    talk(c, k, "a", "and here")
    news = [t for t in texts(last_request(c, "a")) if "late news\n" in t]
    assert len(news) == 1 and "went back from" not in news[0], last_request(c, "a")
    talk(c, k, "a", "again")
    assert len([t for t in texts(last_request(c, "a")) if "late news\n" in t]) == 1
    # News that has come but was shown on no branch goes along to one that knows nothing of it.
    begin(c, k, "b", "one")
    c.rest()
    do(
        k,
        "send",
        "b",
        text=script(
            "begun",
            [tool("bash", command="sleep 0.5; echo unseen", background=True)],
            [tool("bash", command="sleep 30")],
        ),
    )
    k.until(lambda: sum(r["type"] == "started" for r in k.records["b"]) == 2)
    do(k, "stop", "b", turn=k.ask("state", session="b")["turn"])
    c.rest()
    inbox = k.ask("state", session="b")["inbox"]
    assert len(inbox) == 1, inbox
    do(k, "move", "b", **{"from": k.ask("state", session="b")["end"], "to": said(c, "b", "unseen")})
    assert k.ask("state", session="b")["inbox"] == inbox, "the news stayed behind"
    talk(c, k, "b", "instead")
    assert any("unseen\n" in t and "went back from" in t for t in texts(last_request(c, "b")))
    against_log(c.records, c.log)
    c.kill()


def room_by_itself():
    c = logged("room", "\n(options:set! models:window 3000 compaction:keep 400)\n").start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    talk(c, k, "a", "remember " + "a" * 800)
    talk(c, k, "a", script("done", *[[tool("bash", command="echo step%d %s" % (i, "b" * 400))] for i in range(15)]), 40)
    rs = c.records("a")
    summaries = [r for r in rs if r["type"] == "summary"]
    assert len(summaries) >= 2 and rs[-1]["body"]["why"] == "done"
    most = max(r["body"]["tokens"] for r in rs if r["type"] == "reply")
    assert most <= 3000, most
    ran = [r["body"]["text"][:7] for r in rs if r["type"] == "ended"]
    assert ran == ["step%d b" % i if i < 10 else "step%d " % i for i in range(15)], ran
    # The end is kept word for word.
    tree = Tree(rs)
    for s in summaries:
        before, after = tree.read(tree.up[s["n"]])[0], tree.read(s["n"])[0]
        assert after[1:] == before[-len(after[1:]) :] and len(after) > 1
    # Back to before the first summary, all is as it was said.
    k.ask("state", session="a")
    first = summaries[0]["n"]
    do(
        k,
        "move",
        "a",
        **{
            "from": k.ask("state", session="a")["end"],
            "to": [r["n"] for r in rs if r["type"] == "ended" and r["n"] < first][-2],
        },
    )
    talk(c, k, "a", script("x"))
    moved = number(c, "a", "moved")
    there = [
        json.loads(l) for l in open(c.log) if json.loads(l)["session"] == "a" and (json.loads(l)["asked"] or 0) > moved
    ][0]["messages"]
    assert texts(there)[0].startswith("remember aaa") and not any("Summary" in t for t in texts(there))
    n = against_log(c.records, c.log)
    c.kill()
    print("   %d summaries; at most %d of 3000 tokens; %d requests" % (len(summaries), most, n))


def what_was_said_is_looked_up():
    c = logged("recall", "\n(options:set! compaction:keep 10)\n").start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    talk(c, k, "a", "the password is swordfish")
    talk(c, k, "a", script("x", [tool("bash", command="echo the treasure is under the oak")]))
    talk(c, k, "a", "left behind: the key is brass")
    do(k, "move", "a", **{"from": k.ask("state", session="a")["end"], "to": said(c, "a", "left behind")})
    talk(c, k, "a", "three")
    do(k, "make-room", "a", words="")
    c.rest()
    (summary,) = [r for r in c.records("a") if r["type"] == "summary"]
    assert "can be looked up with the tool recall." in summary["body"]["text"], summary

    def recall(**arguments):
        before = len(c.records("a"))
        talk(c, k, "a", script("x", [tool("recall", **arguments)]))
        (r,) = [r["body"] for r in c.records("a")[before:] if r["type"] == "ended"]
        return r["text"]

    found = recall(words="Swordfish TREASURE")
    assert not any("swordfish" in t for t in texts(last_request(c, "a"))[:1]), "it was not summarised away"
    oak = re.search(r"\[(\d+)\] result of bash: the treasure is under the oak", found)
    assert re.search(r"\[\d+\] user: the password is swordfish", found) and oak, found
    # What it was asked and gave before is not found.
    again = recall(words="Swordfish TREASURE")
    assert "calls recall" not in again and "result of recall" not in again, again
    whole = recall(entries=[int(oak[1]), 100000])
    assert whole.startswith("[%s] result of bash:\n  the treasure is under the oak\n  [exit status 0]" % oak[1]), whole
    assert "[100000] there is no entry of that number on this branch" in whole, whole
    # The message that asks has the word too.
    assert "the key is brass" not in recall(words="brass")
    brass = recall(words="brass", all=True)
    assert "user: left behind: the key is brass" in brass, brass
    against_log(c.records, c.log)
    c.kill()


def room_when_asked():
    c = logged("asked", "\n(options:set! compaction:keep 10 stand-in:pause 0.1)\n").start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    for t in ("one", "two", "three"):
        talk(c, k, "a", t)
    # Killed while the summary is made: nothing is half done, and it is made after the start.
    do(k, "make-room", "a", words="Keep the numbers.")
    while not any('"asked": null' in l or '"asked":null' in l for l in open(c.log)):
        time.sleep(0.005)
    c.kill()
    assert not any(r["type"] == "summary" for r in c.records("a"))
    c.start()
    k = c.connect()
    c.rest()
    rs = c.records("a")
    assert [r["type"] for r in rs].count("summary") == 1 and rs[-1]["type"] == "summary", [r["type"] for r in rs]
    asked = [json.loads(l) for l in open(c.log)]
    assert all("Keep the numbers." in r["messages"][0]["text"] for r in asked if r["asked"] is None)
    talk(c, k, "a", "four")
    assert len(last_request(c, "a")) == 3 and texts(last_request(c, "a"))[1:] == ["You said: three", "four"], (
        last_request(c, "a")
    )
    # Stopped while it is made.
    talk(c, k, "a", "five " * 20)
    talk(c, k, "a", "six")
    do(k, "make-room", "a", words="")
    time.sleep(0.1)
    assert do(k, "stop", "a", turn=None)["stopped"]
    c.rest()
    assert [r["type"] for r in c.records("a")].count("summary") == 1 and c.records("a")[-1]["type"] == "turn-ended"
    # Nothing to summarise, and a vendor that fails: it is said, and all goes on.
    k.ask("create", session="b", about=about(c))
    do(k, "make-room", "b", words="")
    c.rest()
    b = c.records("b")
    assert [(r["type"], r["body"]) for r in b[1:]] == [("room-wanted", {"words": ""}), ("room-wanted", {})], b
    assert any("no room could be made in b: there is nothing to summarise" in t for _, t in k.notices), k.notices
    talk(c, k, "b", "hello")
    against_log(c.records, c.log)
    c.kill()


def the_user_is_asked():
    c = Chai("ask")
    c.lib("guard", examples()["guard"])
    extra = "\n(import (guard))\n(options:set! tools:patience 1)\n"
    c.configure(extra)
    c.start()
    k = c.connect()
    did = c.home + "/work/did"
    force = lambda what: tool("bash", command="echo %s >> %s # push --force" % (what, did))

    def question(s, i=0, wait=10):
        end = time.time() + wait
        while time.time() < end:
            q = c.connect().ask("state", session=s)["questions"]
            if len(q) > i:
                return q[i]["n"]
            time.sleep(0.02)
        raise AssertionError("nothing is asked")

    begin(c, k, "a", script("said", [force("yes1"), tool("bash", command="echo free >> %s" % did)], [force("again")]))
    q = question("a")
    while not any(x["outcome"] == "done" for x in results(c, "a").values()):
        time.sleep(0.02)
    # Through seven kills and seven restarts, with nobody there; nothing runs, and the turn is not given up.
    for i in range(7):
        c.kill()
        c.start()
        c.connect().ask("hello")
        time.sleep(0.3)
    for i in range(7):
        try:
            k = c.connect()
            k.ask("restart", now=True)
            k.until(lambda: False, 5)
        except Gone:
            pass
        c.connect().ask("hello")
    time.sleep(1.5)
    assert open(did).read() == "free\n", open(did).read()
    k = c.connect()
    assert [(x["session"], x["asks"]) for x in k.ask("list")["sessions"]] == [("a", 1)]
    assert question("a") == q and not any("held up" in n for _, n in k.notices)
    k.ask("answer", session="a", question=q, text="yes")
    try:
        k.ask("answer", session="a", question=q, text="no")
        raise AssertionError("it was answered twice")
    except RuntimeError:
        pass
    # The same command once more is asked about once more.
    q2 = question("a") if question("a") != q else None
    while not q2:
        q2 = question("a") if question("a") != q else None
    assert open(did).read() == "free\nyes1\n"
    k.ask("answer", session="a", question=q2, text="not now")
    c.rest()
    assert open(did).read() == "free\nyes1\n"
    assert list(results(c, "a").values())[-1]["text"] == "The user did not allow it: not now"
    # Killed between the yes and the command: it runs once. And stopped while it waits: it does not run.
    begin(c, k, "b", script("said", [force("b")]))
    qb = question("b")
    k.ask("answer", session="b", question=qb, text="yes")
    c.kill()
    c.start()
    k = c.connect()
    c.rest()
    assert open(did).read().count("b\n") == 1
    begin(c, k, "c", script("said", [force("c")]))
    qc = question("c")
    turn = k.ask("state", session="c")["turn"]
    assert do(k, "stop", "c", turn=turn)["stopped"]
    c.rest()
    assert "c\n" not in open(did).read() and list(results(c, "c").values())[0]["outcome"] == "stopped"
    try:
        k.ask("answer", session="c", question=qc, text="yes")
        raise AssertionError("a late yes was taken")
    except RuntimeError:
        pass
    # The model's own question.
    begin(c, k, "d", script("said", [tool("ask", question="which colour?")]))
    qd = question("d")
    c.kill()
    c.start()
    k = c.connect()
    k.ask("answer", session="d", question=qd, text="blue")
    c.rest()
    assert [(r["outcome"], r["text"]) for r in results(c, "d").values()] == [("done", "blue")]
    # Going back to before it and asking again is a question of its own.
    talk(c, k, "d", "hm")
    do(k, "move", "d", **{"from": k.ask("state", session="d")["end"], "to": 2})
    do(k, "send", "d", text=script("said", [tool("ask", question="which colour?")]))
    assert question("d") != qd
    c.kill()


def stop_names_its_turn():
    c = Chai("stopturn", STAND_IN % 0.01).start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="sleep 30")]))
    k.until(lambda: any(r["type"] == "started" for r in k.records["a"]))
    turn = k.ask("state", session="a")["turn"]
    assert do(k, "stop", "a", turn=turn, id="s1")["stopped"]
    c.rest()
    do(k, "send", "a", text=script("y", [tool("bash", command="sleep 1; echo whole")]))
    k.until(lambda: sum(r["type"] == "started" for r in k.records["a"]) == 2)
    # The same stop again is answered as it was and stops nothing; a new one that names a turn past stops nothing either.
    assert do(k, "stop", "a", turn=turn, id="s1")["stopped"]
    assert not do(k, "stop", "a", turn=turn, id="s2")["stopped"]
    c.rest()
    assert [r["body"]["why"] for r in c.records("a") if r["type"] == "turn-ended"] == ["stopped", "done"]
    c.kill()


def stop_at_the_very_end():
    c = Chai("veryend")
    c.lib(
        "slow",
        """#!chai
(plugin slow)
(import (chai) (sessions) (timers))
(define (slow next s why waits?) (timers:sleep 1/2) (next s why waits?))
(advice-add! sessions:ending-records slow)
""",
    )
    c.configure("\n(import (slow))\n")
    c.start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="sleep 2", background=True)]))
    k.until(lambda: sum(r["type"] == "reply" for r in k.records["a"]) == 2)
    assert do(k, "stop", "a", turn=k.ask("state", session="a")["turn"])["stopped"]
    k.until(lambda: ended(k, "a"))
    assert [(r["body"]["why"], r["body"]["waits"]) for r in c.records("a") if r["type"] == "turn-ended"] == [
        ("stopped", False)
    ], c.records("a")[-1]
    c.kill()


def restart_waits_for_replies():
    c = Chai("waits", STAND_IN % 0.02).start()
    k = c.connect()
    begin(c, k, "a", script(" ".join("w%d" % i for i in range(100)), [tool("list_subagents")]))
    k.until(lambda: "w5 " in k.live.get("a", (0, ""))[1])
    t = time.time()
    k.ask("restart")
    try:
        k.until(lambda: False, 10)
    except Gone:
        waited = time.time() - t
    c.connect().ask("hello")
    c.rest()
    rs = c.records("a")
    assert sum(r["type"] == "asked" for r in rs) == 2, "the reply was asked for again"
    # Told to do it at once, also after it began to wait.
    k = c.connect()
    begin(c, k, "b", script(" ".join("w%d" % i for i in range(500))))
    k.until(lambda: "w5 " in k.live.get("b", (0, ""))[1])
    t = time.time()
    k.ask("restart")
    time.sleep(0.3)
    try:
        k.ask("restart", now=True)
        k.until(lambda: False, 10)
    except Gone:
        pass
    assert time.time() - t < 1
    c.connect().ask("hello")
    c.kill()
    print("   the first restart waited %.1f s for a reply" % waited)


def many_restarts_are_no_crashes():
    c = Chai("orderly").start()
    k = c.connect()
    begin(c, k, "a", script("x", [tool("bash", command="echo begun; sleep 3; echo whole")]))
    k.until(lambda: any(r["type"] == "started" for r in k.records["a"]))
    for i in range(8):
        try:
            k.ask("restart", now=True)
            k.until(lambda: False, 5)
        except Gone:
            pass
        k = c.connect()
        k.ask("hello")
    c.rest()
    assert [r["outcome"] for r in results(c, "a").values()] == ["done"], results(c, "a")
    c.kill()


CASES = [
    many_restarts_are_no_crashes,
    stop_at_the_very_end,
    the_tree,
    what_follows_no_branch,
    room_by_itself,
    room_when_asked,
    what_was_said_is_looked_up,
    the_user_is_asked,
    stop_names_its_turn,
    restart_waits_for_replies,
]

if __name__ == "__main__":
    run(CASES)
