"""What the model is to be shown, worked out from the records alone and in another way than Chai does it: for each
request the path to it is walked up from its end, and read from the top."""

import json
from chai import calls_of, text_of

TREE = {"created", "asked", "reply", "failed", "started", "ended", "turn-ended", "summary", "note", "moved", "forked"}


class Tree:
    def __init__(self, records):
        self.by, self.up, self.end = {r["n"]: r for r in records}, {}, None
        for r in records:
            if r["type"] in TREE:
                self.up[r["n"]] = r["body"]["to"] if r["type"] == "moved" else self.end
                self.end = r["n"]

    def path(self, n):
        found = []
        while n is not None:
            found.append(self.by[n])
            n = self.up[n]
        return found[::-1]

    def read(self, n):
        """What the model is shown at the record n, the calls begun there and the messages taken."""
        shown, begun, taken, calls, results = [], set(), [], [], {}
        say = lambda at, text, **more: shown.append((at, {"role": "user", "text": text, **more}))
        for r in self.path(n):
            t, b, at = r["type"], r["body"], r["n"]
            if t == "asked":
                assert len(calls) == len(results), "%d: asked while a call had no result" % at
                calls, results = [], {}
                for m in b["takes"]:
                    m = self.by[m]
                    sender, call = m["body"]["from"], m["body"].get("call")
                    assert m["n"] not in taken, "%d: shown twice on one branch" % m["n"]
                    taken.append(m["n"])
                    note = (
                        ", begun in a part of this conversation that the user went back from"
                        if call and call not in begun
                        else ""
                    )
                    say(
                        at,
                        m["body"]["text"]
                        if sender == "user"
                        else "[From %s%s]\n%s" % (sender, note, m["body"]["text"]),
                        **({"images": len(m["body"]["images"])} if "images" in m["body"] else {}),
                    )
            elif t == "reply":
                calls = [
                    dict(id="%d.%d" % (at, i + 1), name=c["name"], arguments=c["arguments"])
                    for i, c in enumerate(calls_of(b))
                ]
                results = {}
                shown.append((at, {"role": "assistant", "text": text_of(b), "calls": calls}))
            elif t == "ended":
                assert b["call"] not in results and b["call"] in [c["id"] for c in calls], (
                    "%d: a result of no open call" % at
                )
                results[b["call"]] = b["text"]
                begun.add(b["call"])
                if len(results) == len(calls):
                    shown += [
                        (at, {"role": "result", "call": c["id"], "name": c["name"], "text": results[c["id"]]})
                        for c in calls
                    ]
            elif t == "summary":
                first = len(shown)
                if "from" in b:
                    first = [i for i, (k, _) in enumerate(shown) if k == b["from"]][0]
                    assert first > 0 and shown[first][1]["role"] != "result", "%d: parts a call from its result" % at
                shown = [
                    (
                        at,
                        {"role": "user", "text": "[Summary of the conversation so far]\n" + b["text"], "summary": True},
                    )
                ] + shown[first:]
            elif t in ("moved", "forked"):
                assert len(calls) == len(results), "%d: moved to between a call and its result" % at
                if "summary" in b:
                    say(
                        at,
                        "The following is a summary of a branch that this conversation came back from:\n\n"
                        "<summary>\n%s\n</summary>" % b["summary"],
                        summary=True,
                    )
                if b.get("told"):
                    say(at, "[From Chai]\n" + b["told"])
        return [m for _, m in shown], begun, taken


def unnamed(messages):
    """Without the names of calls, which the vendor sees under its own, and without what only marks a summary."""
    plain = []
    for m in messages:
        m = {k: v for k, v in m.items() if k not in ("call", "summary")}
        if "calls" in m:
            m["calls"] = [{k: v for k, v in c.items() if k != "id"} for c in m["calls"]]
        plain.append(m)
    return plain


def against_log(records_of, log):
    """Every request that was sent, against the records. Gives how many there were."""
    count = 0
    trees = {}
    with open(log, "rb") as f:
        lines = f.read().split(b"\n")
    for line in lines:
        try:
            r = json.loads(line)
        except ValueError:
            continue  # cut off by a kill, or not to do with a turn
        if r["asked"] is None:
            continue
        s = r["session"]
        if s not in trees:
            trees[s] = Tree(records_of(s))
        want = trees[s].read(r["asked"])[0]
        sent, want = unnamed(r["messages"]), unnamed(want)
        assert sent == want, "%s: the request %d is not its branch:\n%s\n%s" % (
            s,
            r["asked"],
            *next(
                ((json.dumps(a)[:300], json.dumps(b)[:300]) for a, b in zip(sent, want) if a != b),
                (len(sent), len(want)),
            ),
        )
        count += 1
    return count
