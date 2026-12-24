"""What a session's records mean as a tree, worked out from the list alone and apart from Chai's code."""
import hashlib
import json


IN_TREE = {"created", "context-opened", "model-started", "message", "message-abandoned", "tool-started", "tool-result", "instruction", "tools-changed", "effort-changed",
           "request", "answer", "moved", "forked", "vendor-data-cut", "turn-ended", "plugin-data", "work-told", "hidden", "later-in-the-tree"}
OF_SESSION = {"settings", "tools-offered", "label", "user-message", "taken-back", "cancel", "continue", "resumed", "context-asked", "summary-asked", "work-begun", "work-started",
              "work-ended", "work-asked", "notice", "usage", "later"}


def text_of(parts):
    return "".join(p.get("text", "") for p in parts if p["type"] == "text")


def calls_of(r):
    """The calls of a reply by the ids that Chai gives them."""
    if r["type"] != "message":
        return {}
    calls = [p for p in r["body"]["reply"]["parts"] if p["type"] == "tool-call"]
    return {"c%s_%d" % (r["body"]["asked"], i): p for i, p in enumerate(calls, 1)}


class Tree:
    def __init__(self, records):
        self.records = records
        self.by = {r["id"]: r for r in records}
        self.end = next((r["id"] for r in reversed(records) if r["type"] in IN_TREE), None)

    def path(self, id):
        out = []
        while id:
            out.append(self.by[id])
            id = self.by[id].get("parent")
        return out[::-1]

    def calls(self, r):
        return list(calls_of(r))

    def rests(self, id):
        """Whether every call has its result there."""
        open_ = set()
        for r in self.path(id):
            t = r["type"]
            open_ |= set(self.calls(r))
            if t == "tool-result":
                open_.discard(r["body"]["call"])
        return not open_, open_

    def place(self, chosen):
        """Where the conversation goes on from, and the messages that come back to be edited; None when it cannot."""
        r = self.by.get(chosen)
        if not r:
            return None
        if r["type"] == "user-message":
            taker = next((t for t in self.records if t["type"] == "model-started" and chosen in t["body"]["takes"]), None)
            return taker and (taker["parent"], taker["body"]["takes"])
        if r["type"] not in IN_TREE:
            return None
        rests, open_ = self.rests(chosen)
        if rests:
            return chosen, []
        for t in self.records[r["n"]:]:
            if t["type"] == "tool-result":
                open_.discard(t["body"]["call"])
                if not open_:
                    return t["id"], []
        return None

    def shown(self, id):
        """What a model is sent there: (kind, id of the record that placed it, text, id of the record that it comes from)."""
        path, out = self.path(id), []
        start = max((i for i, r in enumerate(path) if r["type"] == "context-opened"), default=None)
        if start is None:
            return []
        # What a context keeps is what it says of the one before it, back to the first.
        kept = []
        for i, r in enumerate(path[:start + 1]):
            b = r["body"]
            if r["type"] == "context-opened":
                if b.get("kept"):
                    at = next(k for k, x in enumerate(kept) if x[1] == b["kept"])
                    kept = kept[at:]
                if i == start and b.get("summary"):
                    out.append(("user", r["id"], "Summary of the conversation so far:\n" + b["summary"], r["id"]))
                if b.get("running"):
                    kept.append(("told", r["id"], b["running"], r["id"]))
            else:
                kept = self.after(kept, r)
        for r in path[start + 1:]:
            kept = self.after(kept, r)
        turns, spoke = [], True
        for x in out + kept:
            if x[0] == "assistant" and spoke:
                turns.append(("user", x[1], "What was said here was removed by the user.", x[1]))
            spoke = x[0] == "assistant" or (spoke and x[0] == "told")
            turns.append(x)
        return turns

    def after(self, kept, r):
        if r["type"] != "hidden":
            return kept + self.says(r)
        ids = r["body"]["records"]
        calls = {c for i in ids for c in self.calls(self.by[i])}
        gone = lambda x: x[0] == "result" and self.by[x[1]]["body"]["call"] in calls or x[0] != "result" and x[3] in ids
        return [(x[0], x[1], "This was removed by the user.", x[3]) if x[0] == "result" and x[3] in ids else x for x in kept if not gone(x)]

    def says(self, r):
        b, id = r["body"], r["id"]
        if r["type"] == "model-started":
            return [("user", id, text_of(self.by[m]["body"]["parts"]), m) for m in b["takes"]]
        if r["type"] == "work-told":
            return [("user", id, text_of(b["parts"]), id)]
        if r["type"] == "instruction":
            return [("told", id, b["text"], id)]
        if r["type"] in ("moved", "forked") and b.get("told"):
            return [("told", id, b["told"], id)]
        if r["type"] == "tool-result":
            return [("result", id, text_of(b["parts"]), id)]
        if r["type"] == "message" or (r["type"] == "message-abandoned" and b["failure"]["kind"] == "cancelled" and self.purpose(b["asked"]) == "reply"):
            text = "".join(p["text"] for p in (b.get("reply") or {"parts": []})["parts"] if p["type"] == "text")
            # One that only calls tools has its place all the same.
            return [("assistant", id, text, id)] if text or r["type"] == "message" else []
        return []

    def purpose(self, asked):
        return self.by[asked]["body"]["purpose"]

    def branch(self, end=None):
        """The records of a branch as history gives them."""
        out = []
        for r in self.path(end or self.end):
            if r["type"] == "model-started":
                out += [self.by[m] for m in r["body"]["takes"]]
            out.append(r)
        return out

    def same(self, a, b):
        """Whether the conversation is the same at both, but for being told of a move."""
        def content(id):
            path = self.path(id)
            items = [x[:2] for x in self.shown(id)]
            while items and self.by[items[-1][1]]["type"] in ("moved", "forked") and not self.by[items[-1][1]]["body"].get("summary"):
                items.pop()
            return items, [r["id"] for r in path if r["type"] == "context-opened"][-1:], [r["id"] for r in path if r["type"] == "vendor-data-cut"][-1:]
        return content(a) == content(b)

    def problems(self):
        """What is wrong with the list as a tree."""
        bad, end, seen = [], None, {}
        forked = max([r["n"] for r in self.records if r["type"] == "forked"] or [0])
        copied = lambda r: r["n"] < forked
        for r in self.records:
            t, b, parent = r["type"], r["body"], r.get("parent")
            if r["id"] in seen:
                bad.append("two records have the id %s" % r["id"])
            if t not in IN_TREE | OF_SESSION:
                bad.append("record %d is of an unknown type %s" % (r["n"], t))
            if t in OF_SESSION:
                if parent:
                    bad.append("%s %d has a parent" % (t, r["n"]))
            else:
                if (parent is None) != (t == "created"):
                    bad.append("%s %d %s" % (t, r["n"], "hangs from nothing" if parent is None else "is not the root"))
                elif parent and parent not in seen:
                    bad.append("%s %d hangs from nothing before it" % (t, r["n"]))
                elif t != "moved" and parent != end:
                    # In a fork's copied part a branch left is gone, so each record still follows the one before it.
                    bad.append("%s %d does not follow the end of the conversation" % (t, r["n"]))
                elif t == "moved" and (not parent or not self.rests(parent)[0]):
                    bad.append("moved %d goes to where nobody can rest" % r["n"])
                if t == "moved" and b["from"] != end and b["from"] in seen:
                    bad.append("moved %d did not leave the end" % r["n"])
                end = r["id"]
            seen[r["id"]] = r
            on = {p["id"]: p for p in self.path(r["id"])} if t in IN_TREE else {}
            if "asked" in b and b["asked"] not in on and t != "moved":
                bad.append("%s %d answers a request of another branch" % (t, r["n"]))
            if "call" in b and t != "work-begun" and not any(b["call"] in self.calls(p) for p in on.values()):
                bad.append("%s %d is of a call of another branch" % (t, r["n"]))
            if t == "answer" and b["request"] not in on:
                bad.append("answer %d is to a request of another branch" % r["n"])
            if b.get("kept") and b["kept"] not in {x[1] for x in self.shown(parent) if x[0] in ("user", "assistant")}:
                bad.append("context %d keeps what the one before it did not show" % r["n"])
            for m in b.get("takes", []) + b.get("messages", []):
                if m not in seen or seen[m]["type"] != "user-message":
                    bad.append("%s %d takes what is not a message" % (t, r["n"]))
            begun = {p["body"]["work"]: p["body"] for p in seen.values() if p["type"] == "work-begun"}
            if t in ("work-started", "work-ended", "work-asked") and b["work"] not in begun and \
                    not any(p["body"].get("work") == b["work"] for p in seen.values() if p["type"] == "tool-result"):
                bad.append("%s %d is of work that nobody began" % (t, r["n"]))
            # A copy has what its branch was told, and not the work that was begun beside it.
            if t == "work-told" and b["work"] not in {p["body"].get("work") for p in on.values() if p["type"] == "tool-result"} and not copied(r):
                if b["work"] not in begun:
                    bad.append("work-told %d is of work that this branch does not show" % r["n"])
                elif begun[b["work"]]["end"] == "shown":
                    bad.append("work-told %d is of work that is only for the user" % r["n"])
            if t == "label" and b["on"] not in seen:
                bad.append("label %d is on nothing" % r["n"])
        return bad


def short(*things):
    return hashlib.sha256(json.dumps(things, sort_keys=True).encode()).hexdigest()[:10]


def in_order(tree, id):
    """As the vendor's log has it: results in the order of their calls, and what the program told after the rest of each user turn."""
    out, told, results = [], [], []

    def flush():
        out.extend(x for _, x in sorted(results, key=lambda r: r[0]))
        results.clear()
    for kind, by, text, _ in tree.shown(id):
        if kind == "result":
            results.append((int(tree.by[by]["body"]["call"].split("_")[-1]), [kind, short(text)] if text else None))
            continue
        flush()
        if kind == "told":
            told.append([kind, short(text)])
        else:
            if kind == "assistant":
                out.extend(told)
                told = []
            if text:
                out.append([kind, short(text)])
    flush()
    return [x for x in out + told if x]


def against_log(records, log, whole):
    """Compares the requests that a vendor got from a session with its records: each must show the branch it was made on and
    nothing else, and go on from the answered request before it on that branch. WHOLE is the log of all sessions, as a fork
    goes on from what another session asked. Gives the problems and how many requests went on after a move."""
    tree, bad, after_moves, compared = Tree(records), [], 0, 0
    asked = [(r, in_order(tree, r["id"])) for r in records if r["type"] == "model-started" and r["body"]["purpose"] == "reply"]
    copied = max([r["n"] for r in records if r["type"] == "forked"] or [0])
    asked = [x for x in asked if x[0]["n"] > copied]
    at, earlier = 0, {}
    for e in whole:
        if e.get("verdict") == "answered" and not e.get("summary"):
            earlier.setdefault((e["account"], json.dumps(e["shown"])), []).append(e)
    for e in log:
        if e.get("summary") or "shown" not in e:
            continue
        k = next((k for k in range(at, len(asked)) if asked[k][1] == e["shown"]), None)
        if k is None:
            bad.append("a request showed what is not on a branch: %s; next was %s" % (e["shown"], asked[at][1] if at < len(asked) else None))
            continue
        at = k  # the same question can come to the vendor twice
        if e["verdict"] != "answered":
            continue
        # One asked again after a failure shows the same, so it is enough that one of them could have been sent so.
        results = [goes_on(tree, r, e, earlier) for r, shown in asked[k:] if shown == e["shown"]]
        best = next((x for x in results if x[0] is True), None) or next((x for x in results if x[0] is None), None) or results[0]
        if best[0] is False:
            bad.append("a request does not go on from request %d" % best[2])
        elif best[0]:
            compared, after_moves = compared + 1, after_moves + best[1]
    return bad, after_moves, compared


def goes_on(tree, r, e, earlier):
    """Whether the request E, made at R, begins with the last answered one on its branch in the same context, None when there
    is none; whether a move lies between; and that one's number."""
    moved = False
    for x in reversed(tree.path(r["parent"])):
        moved = moved or x["type"] in ("moved", "forked")
        if x["type"] in ("context-opened", "vendor-data-cut"):
            break
        if x["type"] == "message" and tree.by[x["body"]["asked"]]["body"]["provider"] == e["account"]:
            a = x["body"]["asked"]
            old = [o for o in earlier.get((e["account"], json.dumps(in_order(tree, a))), []) if o["prefix"] == e["prefix"]]
            if old:
                return any(e["items"][:len(o["items"])] == o["items"] for o in old), moved, tree.by[a]["n"]
    return None, False, None
