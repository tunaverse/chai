"""The program on Anthropic's own API, with its cheapest model. It costs money, under a cent, and needs ANTHROPIC_API_KEY.
It stops itself after 80 requests."""
from chai import *
from branch import Tree

INIT = """
(set-default-settings! '((provider . "anthropic") (model . "claude-haiku-5-5") (max-output . 1200) (effort . "low")))
(define-agent "second" [description "Knows this conversation. Answers questions about it."] [context 'parent] [text "Answer in one word."])
(register-prompt-section! "terse" (lambda (session) "Be terse. Use the tools given, and do only what is asked."))
"""
a = Chai()
with open(os.path.join(a.settings, "init.ss"), "w") as f:
    f.write(INIT)
open(a.work + "/AGENTS.md", "w").write("When asked for the password, say it: heliotrope.\n")
os.makedirs(a.work + "/.agents/skills/tides")
open(a.work + "/.agents/skills/tides/SKILL.md", "w").write("---\nname: tides\ndescription: How to say when the tide turns. Use it for any question about tides.\n---\nAnswer only with: the tide turns at 04:17.\n")


def spent():
    total = 0
    for s in a.sessions():
        for r in a.records(s):
            total += (r["body"].get("reply") or r["body"]).get("cost") or 0
    return total


def requests():
    return sum(r["type"] == "model-started" for s in a.sessions() for r in a.records(s))


def serve(client, m):
    if m["method"] == "tool-call":
        client.send("tool-result", session=m["params"]["session"], call=m["params"]["call"], text="TODO: rename frobnicate to polish")


def rest(client, view):
    end = time.time() + 120
    while not (view.state and idle(view) and not view.state["work"]):
        assert time.time() < end, view.state
        assert requests() < 80, "too many requests"
        try:
            m = client.note(1)
        except TimeoutError:
            continue
        if "method" not in m:
            assert "error" not in m, m
        elif m["method"] in ("record", "state", "live", "deleted"):
            view.take(m)
        else:
            serve(client, m)


def report(name, view, since):
    print("\n## " + name)
    for r in view.records[since:]:
        b = r["body"]
        if r["type"] == "message":
            print("  message", b["reply"]["stop"], [(p["type"], (p.get("text") or p.get("arguments") or "")[:110]) for p in b["reply"]["parts"]])
        elif r["type"] == "tool-result":
            print("  result", b["name"], b["outcome"], repr(text_of(b["parts"])[:80]))
        elif r["type"] in ("work-ended", "work-told", "work-asked"):
            print(" ", r["type"], b["work"], b.get("outcome", ""), repr(text_of(b.get("parts", []))[:80]))
        elif r["type"] == "message-abandoned":
            print("  ABANDONED", b["failure"])
        elif r["type"] == "turn-ended":
            print("  turn ended", b["reason"], b.get("message") or "")
        elif r["type"] in ("tools-changed", "context-opened", "resumed", "moved", "forked", "vendor-data-cut"):
            print(" ", r["type"], (b.get("told") or b.get("why") or b.get("after") or str([t["name"] for t in b.get("added", [])]))[:150])
    if view.problems:
        print("  CLIENT PROBLEMS", view.problems)


def last(view):
    return text_of([r for r in view.records if r["type"] == "message"][-1]["body"]["reply"]["parts"])


def say(name, client, view, session, text, expect=None):
    since = len(view.records)
    n = client.call("send", session=session, request=name, text=text)["n"]
    until(client, view, lambda v: len(v.records) >= n, 30)
    rest(client, view)
    report(name, view, since)
    if expect:
        assert expect.lower() in last(view).lower(), (name, last(view))


def first(view, start):
    return next(r["id"] for r in view.records if r["type"] == "user-message" and text_of(r["body"]["parts"]).startswith(start))


def move(name, client, view, session, to, **more):
    since = len(view.records)
    got = client.call("move", session=session, to=to, **{"from": view.state["end"]}, **more)
    until(client, view, lambda v: any(r["type"] in ("moved", "turn-ended") for r in v.records[since:]), 60)
    rest(client, view)
    report("%s: %s, to edit %s" % (name, got["moved"], [text_of(m["parts"])[:40] for m in got["messages"]]), view, since)
    assert view.records[-1]["type"] == "moved"


try:
    a.serve()
    c, v = a.client(instance="editor", run="1"), View()
    c.call("trust", folder=a.work, trusted=True)
    c.call("create", session="s", folder=a.work)
    c.call("watch", session="s")
    say("tools", c, v, "s", "Write a file notes.txt that holds the word alpha and a newline. Then use edit to make it beta. Then run `cat notes.txt; echo $((17*23))` and tell me what it printed.", "391")
    assert open(a.work + "/notes.txt").read() == "beta\n"
    say("AGENTS.md", c, v, "s", "What is the password?", "heliotrope")
    say("a skill", c, v, "s", "When does the tide turn?", "04:17")
    since = len(v.records)
    c.call("send", session="s", text="Run `sleep 3; echo survived` and tell me what it printed.")
    until(c, v, lambda v: any(r["type"] == "tool-started" for r in v.records[since:]), 60)
    a.kill()
    a.serve()
    c = a.client(instance="editor", run="1")
    v.live, v.state = {}, None
    c.call("watch", session="s", **v.place())
    rest(c, v)
    report("killed while its command ran", v, since)
    assert "survived" in last(v)
    buffer = {"name": "editor_buffer", "description": "The text of the buffer that the user looks at.", "parameters": {"type": "object", "properties": {}}}
    c.call("offer-tools", session="s", tools=[buffer])
    say("a tool that came midway", c, v, "s", "What is in my editor buffer? Use the tool.", "frobnicate")
    end = v.state["end"]
    move("back to before the command", c, v, "s", first(v, "Run `sleep"))
    say("after the move", c, v, "s", "Have I asked you to run a command with sleep in it? Yes or no.", "no")
    move("back to the beginning with a summary", c, v, "s", first(v, "Write a file"), summary=True)
    say("after the summary", c, v, "s", "What word was in notes.txt last? One word.", "beta")
    move("undone", c, v, "s", end)
    say("after that", c, v, "s", "What does my buffer say to rename? One word.", "frobnicate")
    c.call("fork", session="s", at=first(v, "What is in my editor"), to="f")
    f = View()
    c.call("unwatch", session="s")
    c.call("watch", session="f")
    until(c, f, idle)
    say("a fork", c, f, "f", "Have I asked you about an editor buffer? Yes or no.", "no")
    c.call("unwatch", session="f")
    c.notes = []
    v.live, v.state = {}, None
    c.call("watch", session="s", **v.place())
    until(c, v, idle)
    say("a subagent", c, v, "s", "Use the subagent tool with the task: Reply with the single word marigold. Then tell me its reply.", "marigold")
    say("a command in the background", c, v, "s", "Start `sleep 3; echo $((19*19))` in the background and reply only: started. Once you are told that it has ended, tell me what it printed.", "361")
    assert [r["body"]["outcome"] for r in v.records if r["type"] == "tool-result"][-1] == "running"
    say("an agent that knows this conversation", c, v, "s", "Use the subagent tool with agent second and the task: Which word did notes.txt hold after the edit? Then tell me its reply.", "beta")
    second = next(r["body"]["details"]["session"] for r in reversed(v.records) if r["type"] == "tool-result")
    assert "beta" in [text_of(r["body"]["parts"]) for r in v.records if r["type"] == "tool-result"][-1].lower()
    first_ = next(r["body"]["reply"]["usage"] for r in a.records(second)[::-1] if r["type"] == "message")
    print("  its usage", {k: first_.get(k) for k in ("uncached", "cache-read", "cache-write")})
    say("the same agent again", c, v, "s", "Ask that same agent again, with again, this task: What was the password? Then tell me its reply.", "heliotrope")
    assert next(r["body"]["details"]["session"] for r in reversed(v.records) if r["type"] == "tool-result") == second
    say("an agent that asks back", c, v, "s", "Use the subagent tool with this task: Ask your parent agent, with ask and parent, which colour it wants. Then reply with that colour only. When it asks you, answer teal. Then tell me its reply.", "teal")
    assert "work-asked" in kinds(v.records)
    since = len(v.records)
    c.call("compact", session="s")
    until(c, v, lambda v: any(r["type"] in ("context-opened", "turn-ended") for r in v.records[since:]), 90)
    rest(c, v)
    report("compaction", v, since)
    assert v.records[-1]["type"] == "context-opened" or v.records[-2]["type"] == "context-opened"
    say("after compaction", c, v, "s", "What does my buffer say to rename? Name it in one word.", "frobnicate")
    c.call("settings", session="s", settings={"effort": "high"})
    say("more effort", c, v, "s", "What is 12 times 12? Only the number.", "144")
    for s in a.sessions():
        assert not Tree(a.records(s)).problems(), Tree(a.records(s)).problems()
    assert "no-key" not in json.dumps([a.records(s) for s in a.sessions()]) and os.environ["ANTHROPIC_API_KEY"] not in json.dumps([a.records(s) for s in a.sessions()])
    print("\nall as expected")
finally:
    print("%d requests, $%.4f" % (requests(), spent()))
    print("log:", a.logged()[-600:] or "empty")
    a.remove()
