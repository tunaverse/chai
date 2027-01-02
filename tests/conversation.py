"""What a client can do with a conversation: send pictures, have a message wait for the turn's end, take it back or
send it on after a stop, leave a branch with a summary of it, name a session, answer a question that has choices, and
read a command's output as it comes. conversation.py [NAME ...]"""

import base64, hashlib
from cases import *
from commands import Terminal
from branch import against_log
from tree_cases import do, last_request, logged, said, talk, texts

# A picture of one dot.
DOT = base64.b64decode(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="
)
PICTURE = {"type": "image/png", "data": base64.b64encode(DOT).decode()}


def of(c, s, type):
    return [r for r in c.records(s) if r["type"] == type]


def until(ready, wait=20, what=""):
    end = time.time() + wait
    while not ready():
        assert time.time() < end, "no %s in %d s" % (what, wait)
        time.sleep(0.02)


def taken(c, s):
    """The texts that each request of the session took."""
    by = {r["n"]: r["body"] for r in c.records(s)}
    return [[by[n]["text"] for n in r["body"]["takes"]] for r in of(c, s, "asked")]


def waiting(k, s):
    return k.ask("state", session=s)["waiting"]


def at_work(c, k, s, seconds=2):
    """A session whose turn runs a command for so long and then goes on."""
    k.ask("create", session=s, about=about(c))
    do(k, "send", s, text=script("done", [tool("bash", command="sleep %s" % seconds)]), id="first")
    until(lambda: of(c, s, "started"), 20, "command")


def pictures_with_a_message():
    c = logged("pictures")
    c.env["ANTHROPIC_API_KEY"] = "none"
    c.start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    talk(c, k, "a", "before")
    do(k, "send", "a", text="look", images=[PICTURE], id="look")
    until(lambda: len(of(c, "a", "turn-ended")) == 2, 20, "turn")
    message = of(c, "a", "message")[-1]["body"]
    name = hashlib.sha256(DOT).hexdigest() + ".png"
    assert message["images"] == [{"type": "image/png", "file": name}], message
    with open(c.data + "/pictures/" + name, "rb") as f:
        assert f.read() == DOT
    assert last_request(c, "a")[-1] == {"role": "user", "text": "look", "images": 1}, last_request(c, "a")
    for wrong, why in [
        ({"type": "image/png", "data": base64.b64encode(b"text").decode()}, "not the type"),
        ({"type": "image/tiff", "data": PICTURE["data"]}, "not an image type"),
        ({"type": "image/png", "data": "!!!"}, "not base64"),
    ]:
        try:
            do(k, "send", "a", text="x", images=[wrong])
            raise AssertionError("taken: %s" % wrong)
        except RuntimeError as e:
            assert why in str(e), e
    # The stand-in vendor's model is not known, and the others say.
    assert k.ask("state", session="a")["pictures"] is None
    models = {m["model"]: m["images"] for m in k.ask("models")["models"]}
    assert models["anthropic/claude-haiku-5-5"] is True and set(models.values()) <= {True, False}, models
    # A vendor without the key that it is to have from the environment is not offered.
    assert not [m for m in models if m.startswith("openai/")], models
    # A message that is gone back to comes with its pictures.
    m = do(k, "move", "a", **{"from": k.ask("state", session="a")["end"], "to": said(c, "a", "look")})
    assert m["messages"] == ["look"] and m["images"] == [[{"type": "image/png", "file": name}]], m
    c.kill()


def into_the_turn_or_after_it():
    c = logged("follow").start()
    k = c.connect()
    at_work(c, k, "a")
    do(k, "send", "a", text="after one", when="after")
    do(k, "send", "a", text="into it", when="now")
    do(k, "send", "a", text="after two", when="after")
    assert [(w["text"], w["after"], w["held"]) for w in waiting(k, "a")] == [
        ("after one", True, False),
        ("into it", False, False),
        ("after two", True, False),
    ], waiting(k, "a")
    until(lambda: len(of(c, "a", "turn-ended")) == 3, 30, "three turns")
    assert taken(c, "a")[1:] == [["into it"], ["after one"], ["after two"]], taken(c, "a")
    assert waiting(k, "a") == []
    # Between two turns there is nothing to wait for.
    do(k, "send", "a", text="at once", when="after")
    until(lambda: len(of(c, "a", "turn-ended")) == 4, 20, "turn")
    c.kill()


def what_waits_is_taken_back():
    c = Chai("back", STAND_IN % 0).start()
    k = c.connect()
    at_work(c, k, "a")
    do(k, "send", "a", text="stays", id="x")
    do(k, "send", "a", text="goes", id="y", when="after", images=[PICTURE])
    back = k.ask("take-back", session="a", id="t1", message="y")
    assert back["text"] == "goes" and back["images"][0]["type"] == "image/png", back
    again = k.ask("take-back", session="a", id="t1", message="y")
    assert again["text"] == "goes", again
    # Taken back already, by another request.
    assert k.ask("take-back", session="a", id="t2", message="y")["taken"]
    assert [w["id"] for w in waiting(k, "a")] == ["x"], waiting(k, "a")
    c.rest()
    assert k.ask("take-back", session="a", id="t3", message="x")["taken"]
    assert taken(c, "a") == [[script("done", [tool("bash", command="sleep 2")])], ["stays"]], taken(c, "a")
    try:
        k.ask("take-back", session="a", id="t4", message="nothing")
        raise AssertionError("a message that there is none of was taken back")
    except RuntimeError as e:
        assert "no such message" in str(e), e
    c.kill()


def a_stop_keeps_what_waits():
    c = Chai("held", STAND_IN % 0).start()
    k = c.connect()
    at_work(c, k, "a", 30)
    do(k, "send", "a", text="one", id="a1")
    do(k, "send", "a", text="two", id="a2", when="after")
    do(k, "send", "a", text="three", id="a3")
    stopped = do(k, "stop", "a", turn=k.ask("state", session="a")["turn"])
    assert stopped["stopped"] and stopped["waiting"] == ["a1", "a2", "a3"], stopped
    c.rest()
    assert [(w["id"], w["held"]) for w in waiting(k, "a")] == [("a1", True), ("a2", True), ("a3", True)]
    do(k, "send", "a", text="new")
    until(lambda: len(of(c, "a", "turn-ended")) == 2, 20, "turn")
    assert taken(c, "a")[1:] == [["new"]], taken(c, "a")
    c.kill()
    c.start()
    k = c.connect()
    assert [(w["id"], w["held"]) for w in waiting(k, "a")] == [("a1", True), ("a2", True), ("a3", True)]
    k.ask("send-on", session="a", id="on1", message="a1")
    until(lambda: len(of(c, "a", "turn-ended")) == 3, 20, "turn")
    assert taken(c, "a")[2:] == [["one"]] and [w["id"] for w in waiting(k, "a")] == ["a2", "a3"], taken(c, "a")
    assert k.ask("take-back", session="a", id="t", message="a2")["text"] == "two"
    k.ask("send-on", session="a", id="on2")
    until(lambda: len(of(c, "a", "turn-ended")) == 4, 20, "turn")
    assert taken(c, "a")[3:] == [["three"]] and waiting(k, "a") == [], taken(c, "a")
    c.kill()


def talked(name, pause):
    """A session of three turns, and the Chai whose stand-in takes five times PAUSE for a summary."""
    c = logged(name).start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    for t in ("one", "two", "three"):
        talk(c, k, "a", t)
    c.kill()
    c.configure("(options:set! stand-in:log %s stand-in:pause %s)\n" % (json.dumps(c.log), pause))
    c.start()
    k = c.connect()
    return c, k, k.ask("state", session="a")["end"]


def leave(c, k, **fields):
    end = k.ask("state", session="a")["end"]
    return do(k, "move", "a", **{"from": end, "to": said(c, "a", "two"), **fields})


def a_move_leaves_a_summary():
    c, k, end = talked("left", 0.2)
    m = leave(c, k, instructions="keep the numbers", id="leaving")
    assert m["summarising"] and m["messages"] == ["two"], m
    assert k.ask("state", session="a")["moving"] == {"to": m["place"]} and c.busy() == ["a"]
    try:
        leave(c, k, summary=True)
        raise AssertionError("two moves at one time")
    except RuntimeError as e:
        assert "at work" in str(e), e
    c.rest()
    moved = of(c, "a", "moved")[-1]["body"]
    assert (moved["to"], moved["from"], moved["model"]) == (m["place"], end, "stand-in") and moved["summary"], moved
    assert moved["tokens"] > 0 and k.ask("state", session="a")["moving"] is None
    asked_for = [r for r in map(json.loads, open(c.log)) if r["asked"] is None][-1]["messages"][0]["text"]
    assert "keep the numbers" in asked_for and "[User]: three" in asked_for and "[User]: one" not in asked_for
    assert leave(c, k, instructions="keep the numbers", id="leaving")["place"] == m["place"]
    talk(c, k, "a", "four")
    shown = texts(last_request(c, "a"))
    assert shown[0] == "one" and shown[-1] == "four" and "three" not in shown, shown
    assert shown[2].startswith("The following is a summary of a branch that this conversation came back from:"), shown
    against_log(lambda s: c.records(s), c.log)
    c.kill()


def what_is_sent_during_a_summary_is_for_the_new_place():
    c, k, end = talked("meanwhile", 0.3)
    leave(c, k, summary=True)
    do(k, "send", "a", text="meanwhile")
    assert [w["text"] for w in waiting(k, "a")] == ["meanwhile"]
    until(lambda: len(of(c, "a", "turn-ended")) == 4, 20, "turn")
    assert taken(c, "a")[-1] == ["meanwhile"] and of(c, "a", "asked")[-1]["n"] > of(c, "a", "moved")[-1]["n"]
    c.kill()


def a_move_that_does_not_happen():
    c, k, end = talked("stays", 1)

    def stayed(why):
        c.rest()
        state = k.ask("state", session="a")
        assert state["end"] == end and state["moving"] is None and state["step"] == "rest", state
        assert why in of(c, "a", "move-failed")[-1]["body"]["why"] and not of(c, "a", "moved"), of(
            c, "a", "move-failed"
        )

    # Stopped. What is sent after the stop waits for nothing.
    leave(c, k, summary=True)
    do(k, "send", "a", text="before the stop", id="early")
    until(lambda: any(r["asked"] is None for r in map(json.loads, open(c.log))), 20, "request")
    stopped = do(k, "stop", "a", turn=None)
    assert stopped["stopped"] and stopped["waiting"] == ["early"], stopped
    stayed("stopped")
    assert [(w["id"], w["held"]) for w in waiting(k, "a")] == [("early", True)]
    k.ask("take-back", session="a", id="t", message="early")
    # Failed: what was sent meanwhile was meant for the other place, and waits.
    leave(c, k, instructions="fail-the-summary")
    do(k, "send", "a", text="for there", id="there")
    stayed("out of order")
    assert [(w["id"], w["held"]) for w in waiting(k, "a")] == [("there", True)]
    k.ask("take-back", session="a", id="t2", message="there")
    # Killed.
    leave(c, k, summary=True)
    do(k, "send", "a", text="for there", id="again")
    c.kill()
    c.start()
    k = c.connect()
    stayed("Chai ended")
    assert [(w["id"], w["held"]) for w in waiting(k, "a")] == [("again", True)]
    assert not of(c, "a", "restarted")
    c.kill()


def a_move_without_a_plugin_that_summarises():
    c = Chai("nosummary", install=False)
    write(c.config + "/init.ss", INIT.replace("(use-plugin compaction)\n", "") + STAND_IN % 0)
    c.command("--install", timeout=900, check=True)
    c.start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    for t in ("one", "two"):
        talk(c, k, "a", t)
    leave(c, k, summary=True)
    c.rest()
    assert "no plugin summarises" in of(c, "a", "move-failed")[-1]["body"]["why"]
    c.kill()


def with_an_agent(name, task, *more):
    """A parent that has an agent work on TASK and then goes on with the steps MORE, and the Chai whose stand-in takes
    five seconds for a summary."""
    c = logged(name, "(options:set! stand-in:pause 1/1000 stand-in:summary-seconds 5)").start()
    k = c.connect()
    k.ask("create", session="p", about=about(c))
    do(k, "send", "p", text=script("x", [tool("subagent", task=task)], *more))
    until(lambda: c.sessions() != ["p"], 20, "agent")
    agent = [s for s in c.sessions() if s != "p"][0]
    return c, k, agent


def leave_the_task(k, c, agent):
    end = k.ask("state", session=agent)["end"]
    return do(k, "move", agent, **{"from": end, "to": of(c, agent, "message")[0]["n"], "summary": True})


def turns(c, s):
    return [(r["body"]["why"], r["body"]["waits"]) for r in of(c, s, "turn-ended")]


def a_move_that_fails_keeps_no_news_back():
    c, k, agent = with_an_agent("waiting", script("began", [tool("bash", command="sleep 8", background=True)]))
    until(lambda: turns(c, agent) == [("done", True)], 20, "the agent's wait")
    leave_the_task(k, c, agent)
    c.kill()
    c.start()
    k = c.connect()
    c.rest(30)
    assert turns(c, agent)[-1] == ("done", False), turns(c, agent)
    assert [r["body"]["from"] for r in of(c, "p", "message")][-1] == "the agent " + agent
    c.kill()


def a_stop_of_a_move_ends_a_wait():
    c, k, agent = with_an_agent("stopped-wait", script("began", [tool("bash", command="sleep 60", background=True)]))
    until(lambda: turns(c, agent) == [("done", True)], 20, "the agent's wait")
    leave_the_task(k, c, agent)
    do(k, "stop", agent, turn=None)
    until(lambda: any("stopped" == r["body"].get("outcome") for r in of(c, "p", "message")), 20, "word to the parent")
    assert turns(c, agent)[-1] == ("stopped", False), turns(c, agent)
    c.kill()


def a_move_of_an_idle_agent_is_not_waited_for():
    c, k, agent = with_an_agent("idle", "hello", [tool("bash", command="sleep 3")])
    until(lambda: turns(c, agent) and of(c, "p", "started")[1:], 20, "the agent's end")
    leave_the_task(k, c, agent)
    until(lambda: turns(c, "p"), 40, "the parent's end")
    assert turns(c, "p") == [("done", False)], turns(c, "p")
    c.kill()


def named_by_the_user():
    c = Chai("name", STAND_IN % 0).start()
    k = c.connect()
    k.ask("create", session="a", about={"folder": c.home + "/work", "title": "made"})
    title = lambda k: [s["about"]["title"] for s in k.ask("list")["sessions"] if s["session"] == "a"]
    assert title(k) == ["made"]
    do(k, "name", "a", title="A better name")
    assert title(k) == ["A better name"]
    talk(c, k, "a", "hello")
    c.kill()
    c.start()
    assert title(c.connect()) == ["A better name"]
    c.kill()


def a_question_with_choices():
    c = Chai("choices", STAND_IN % 0).start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    do(k, "send", "a", text=script("x", [tool("ask", question="Which?", choices=["this", "that"])]))
    until(lambda: of(c, "a", "question"), 20, "question")
    (asked,) = k.ask("state", session="a")["questions"]
    assert asked["choices"] == ["this", "that"] and asked["text"].endswith("Which?"), asked
    k.ask("answer", session="a", question=asked["n"], text="neither")
    c.rest()
    assert [r["text"] for r in results(c, "a").values()] == ["neither"], results(c, "a")
    c.kill()


NOISY = """#!chai
(plugin noisy)
(import (chai) (sessions) (tools))
(define %once? #t)
(advice-add! sessions:next-step
  (lambda (next s)
    (when (and %once? (equal? (sessions:id s) "a"))
      (set! %once? #f)
      (report-warning 'noisy "from the loop"))
    (next s)))
(tools:add! "noisy" "x" '() (lambda (call) (report-warning 'noisy "from a call") "done"))
"""


def a_notice_says_what_it_is_about():
    c = Chai("about")
    c.lib("noisy", NOISY)
    c.configure("(import (noisy))\n" + STAND_IN % 0)
    c.start()
    k = c.connect()
    notices = []
    k.log = lambda m: notices.append(m) if "notice" in m else None
    k.ask("create", session="a", about=about(c))
    do(k, "send", "a", text=script("x", [tool("noisy")], [tool("ask", question="Which?")]))
    until(lambda: len(notices) >= 3, 20, "notices")
    by = {m["notice"].split(": ")[-1]: m for m in notices}
    for said in ("from the loop", "from a call"):
        assert by[said].get("session") == "a" and "asks" not in by[said], by[said]
    asked = by["Which?"]
    assert asked["session"] == "a" and asked["asks"] == of(c, "a", "question")[0]["n"], (asked, of(c, "a", "question"))
    c.kill()


def output_in_pieces():
    c = Chai("output", STAND_IN % 0).start()
    k = c.connect()
    k.ask("create", session="a", about=about(c))
    command = "echo start; until [ -e go ]; do sleep 0.05; done; for i in $(seq 4000); do printf '€€€€€€€€€€'; done"
    do(k, "send", "a", text=script("x", [tool("bash", command=command)]))
    until(lambda: of(c, "a", "started"), 20, "command")
    call = of(c, "a", "started")[0]["body"]["call"]
    ask = lambda since: k.ask("output", session="a", call=call, **{"from": since})
    until(lambda: ask(0)["text"] == "start\n", 20, "output")
    first = ask(0)
    assert (first["from"], first["to"], first["done"]) == (0, 6, False), first
    assert ask(6)["text"] == "" and ask(1000)["to"] == 6
    write(c.home + "/work/go", "")
    c.rest()
    pieces, at = [], 0
    while True:
        piece = ask(at)
        pieces.append(piece["text"])
        at = piece["to"]
        if piece["done"]:
            break
    assert "".join(pieces) == "start\n" + "€" * 40000 and len(pieces) == 2, (len(pieces), at)
    for wrong in ("../4.1", "..", "4..1", "9.9"):
        try:
            k.ask("output", session="a", call=wrong)
            raise AssertionError("output of %r" % wrong)
        except RuntimeError:
            pass
    c.kill()


def the_same_in_a_terminal():
    c = Chai("talking", STAND_IN % 0)
    with open(c.home + "/work/dot.png", "wb") as f:
        f.write(DOT)
    c.start()
    k = c.connect()
    begin(c, k, "main", "one")
    c.rest()
    t = Terminal(c, "main")
    t.until("-- done")
    t.type(":picture dot.png what is this")
    t.until("> what is this (1 pictures)", "-- done")
    t.type(script("done", [tool("bash", command="sleep 3")]))
    t.until("* bash")
    t.type(":then later")
    t.until("> later (for after this turn)")
    t.type("never mind")
    t.until("> never mind")
    t.type(":take-back")
    t.until("taken back: never mind", "-- taken back")
    t.type(":waiting")
    t.until("waits: later")
    t.until("You said: later", "-- done")
    t.type(":name Talking")
    t.until("-- now called Talking")
    t.type(script("chosen", [tool("ask", question="Which?", choices=["this", "that"])]))
    t.until("1. this", "2. that")
    t.type(":answer 2")
    t.until("= that", "-- done")
    t.type(":leave %d the numbers" % said(c, "main", "later"))
    t.until("summarising the branch left", "with a summary of the branch left")
    t.type(script("out", [tool("bash", command="echo from the command")]))
    t.until("-- done")
    t.type(":output %s" % of(c, "main", "started")[-1]["body"]["call"])
    t.until("from the command\n")
    t.type(script("done", [tool("bash", command="sleep 30")]))
    t.until("* bash")
    t.type("held back")
    t.until("> held back")
    t.type(":stop")
    t.until("-- stopped")
    t.type(":send-on")
    t.until("-- what waited is sent on", "You said: held back")
    t.close()
    c.kill()


CASES = [
    pictures_with_a_message,
    into_the_turn_or_after_it,
    what_waits_is_taken_back,
    a_stop_keeps_what_waits,
    a_move_leaves_a_summary,
    what_is_sent_during_a_summary_is_for_the_new_place,
    a_move_that_does_not_happen,
    a_move_without_a_plugin_that_summarises,
    a_move_that_fails_keeps_no_news_back,
    a_stop_of_a_move_ends_a_wait,
    a_move_of_an_idle_agent_is_not_waited_for,
    named_by_the_user,
    a_question_with_choices,
    a_notice_says_what_it_is_about,
    output_in_pieces,
    the_same_in_a_terminal,
]

if __name__ == "__main__":
    run(CASES)
