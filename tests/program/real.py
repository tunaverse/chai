"""The program against Anthropic's real API, on the cheapest model. Stops itself after 40 model calls."""
from agent import *
from branch import Tree
a = Agent(init=os.path.join(ROOT, "tests/init-real.ss"))
a.serve()
S = "real"
c, v = a.client(instance="editor", run="1"), View()
def cost():
    t = [0, 0, 0, 0]
    for s in a.sessions():
        for r in a.records(s):
            u = (r["body"].get("reply") or r["body"]).get("usage") or {}
            for i, k in enumerate(("uncached", "cache-read", "cache-write", "output")): t[i] += u.get(k) or 0
    return t
def calls(): return sum(r["type"] == "model-started" for s in a.sessions() for r in a.records(s))
def watch(client, view, s):
    client.call("watch", session=s, **view.place())
def idle(client, view, n, serve=None):
    end = time.time() + 90
    while True:
        assert time.time() < end, view.state
        assert calls() < 40, "too many model calls"
        st = view.state
        if st and st.get("through", 0) >= n and not st["open"] and st["activity"] != "working": return
        try: m = client.note(1)
        except TimeoutError: continue
        if "method" not in m:
            if "error" in m: print("  ERROR REPLY", m["error"])
            continue
        view.take(m) if m["method"] in ("record", "state", "live", "deleted") else serve and serve(client, m)
def report(name, view, since):
    new = view.records[since:]
    print("\n## " + name)
    for r in new:
        b = r["body"]
        if r["type"] == "message":
            print("  message", b["reply"]["stop"], [(p["type"], (p.get("text") or p.get("arguments") or "")[:110]) for p in b["reply"]["parts"]])
        elif r["type"] in ("tool-result",): print("  tool-result", b["name"], b["outcome"], repr(b["text"][:80]))
        elif r["type"] == "message-abandoned": print("  ABANDONED", b["failure"]["message"], "| stop", (b.get("reply") or {}).get("vendor-stop"), [(p["type"], (p.get("text") or p.get("arguments") or "")[:260]) for p in (b.get("reply") or {}).get("parts", [])], json.dumps((b.get("reply") or {}).get("usage"))[:200])
        elif r["type"] == "turn-ended": print("  turn-ended", b["reason"], b.get("message") or "")
        elif r["type"] in ("vendor-data-cut", "tools-changed", "context-opened", "resumed", "instruction", "moved", "forked"): print(" ", r["type"], b.get("told") or b.get("why") or b.get("after") or [t["name"] for t in b.get("added", [])] or b.get("removed") or "")
    if view.problems: print("  CLIENT PROBLEMS", view.problems)
def say(name, text, client=None, view=None, s=S, serve=None):
    client, view = client or c, view or v
    since = len(view.records)
    n = client.call("send", session=s, text=text, mode="follow-up", request=name)["n"]
    idle(client, view, n, serve); report(name, view, since)
def serve(client, m):
    if m["method"] == "tool-call": client.send("tool-result", session=m["params"]["session"], call=m["params"]["call"], outcome="done", text="TODO: rename frobnicate to polish")
def move(name, chosen, text, s=S, client=None, view=None, **k):
    client, view = client or c, view or v
    since = len(view.records)
    got = client.call("move", session=s, to=chosen, **{"from": view.state["end"], **k})
    end = time.time() + 90
    while not any(r["type"] in ("moved", "turn-ended") for r in view.records[since:]):
        assert time.time() < end, view.state
        try: m = client.note(1)
        except TimeoutError: continue
        if m.get("method") in ("record", "state", "live"): view.take(m)
    report(name + ": moved " + got["moved"] + ", to edit: " + str([m["text"][:60] for m in got["messages"]]), view, since)
    idle(client, view, len(view.records))
    say(name, text, client, view, s, serve)
def said(view, start): return next(r["id"] for r in view.records if r["type"] == "user-message" and r["body"]["text"].startswith(start))
try:
    c.call("create", session=S, folder=a.work, environment={"PATH": os.environ["PATH"]}); watch(c, v, S)
    say("1 two tools", "Write a file notes.txt containing the word alpha. Then run `wc -c notes.txt; echo $((17*23))` and tell me both numbers.")
    since = len(v.records)
    n = c.call("send", session=S, text="Run `sleep 3; echo survived` and tell me what it printed.", mode="follow-up", request="k")["n"]
    end = time.time() + 40
    while not any(r["type"] == "tool-started" for r in v.records[since:]) and time.time() < end:
        try:
            m = c.note(1)
            if m.get("method") in ("record", "state", "live"): v.take(m)
        except TimeoutError: pass
    a.kill(); a.serve(); c = a.client(instance="editor", run="1"); watch(c, v, S); idle(c, v, n); report("2 killed while its command ran", v, since)
    tool = {"name": "editor_buffer", "description": "Text of the buffer the user is looking at, unsaved edits included.", "parameters": {"type": "object", "properties": {}}}
    c.call("offer-tools", session=S, tools=[tool])
    say("3 a tool that arrived midway", "What is in my editor buffer right now? Use the tool.", serve=serve)
    end = v.state["end"]
    result = [r for r in v.records if r["type"] == "tool-result"][-1]
    move("3a moved back to before the command", said(v, "Run `sleep"), "What was the last command I asked you to run? One sentence.")
    move("3b moved into the turn with the late tool, its reasoning still there", result["id"], "Say what the tool gave you, in five words.")
    move("3c moved to the beginning with a summary", said(v, "Write a file"), "What do you know of my editor buffer? One sentence.", summary=True)
    since = len(v.records); c.call("move", session=S, to=end, **{"from": v.state["end"]}); idle(c, v, since + 1); report("3d the move undone", v, since)
    d, dv = a.client(), View()
    d.call("fork", session=S, at=said(v, "What is in my editor"), to="early"); watch(d, dv, "early"); idle(d, dv, 1)
    say("3e a fork from before the late tool", "Have I asked you about an editor buffer? One sentence.", d, dv, "early")
    print("  the fork's records:", len(dv.records), "of", len(v.records), "problems:", Tree(dv.records).problems())
    d.close()
    c.call("offer-tools", session=S, tools=[])
    say("4 the tool withdrawn", "Can you still read my editor buffer? One sentence, do not use bash.", serve=serve)
    c.call("fork", session=S, to="fork"); fv = View(); watch(c, fv, "fork")
    say("5 fork", "Which two numbers did you report first?", view=fv, s="fork")
    c.close(); c = a.client(instance="editor", run="1"); watch(c, v, S)
    since = len(v.records); c.call("compact", session=S); end = time.time() + 60
    while not any(r["type"] == "context-opened" for r in v.records[since:]) and time.time() < end:
        try:
            m = c.note(1)
            if m.get("method") in ("record", "state", "live"): v.take(m)
        except TimeoutError: pass
    report("6 compaction", v, since)
    say("7 after compaction", "What did my buffer say to rename?")
    print("\nproblems of the tree:", Tree(v.records).problems(), "; history is the branch:", c.call("history", session=S, limit=1000)["records"] == Tree(v.records).branch())
finally:
    t = cost(); print("\nmodel calls", calls(), "tokens uncached/read/written/output", t, "about $%.5f" % (t[0]*1e-7 + t[1]*1e-8 + t[2]*1.25e-7 + t[3]*5e-7))
    log = a.logged(); print("log:", log[-600:] if log else "empty"); a.remove()
