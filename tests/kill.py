"""kill.py SEED KILLS: kills Chai at random moments, or, on Linux, at a system call that writes, with messages, calls,
background commands, subagents, stops, moves, copies, labels, summaries and questions under way. After every ten kills
all must come to rest, and the records and what the commands did must agree."""

import base64, collections, random, re
from chai import *
from cases import die_so
from branch import Tree, against_log

SEED, KILLS = int(sys.argv[1]), int(sys.argv[2])
NAME = os.environ.get("KILL_HOME", "kill%d" % SEED)
random.seed(SEED)
POINTS = [("fdatasync", 60)] * 4 + [
    ("fsync", 30),
    ("mkdir", 20),
    ("rename", 6),
    ("posix_spawnattr_init", 6),
    ("posix_spawnattr_destroy", 6),
]
counts, serial, restarts = collections.Counter(), 0, []


def token():
    global serial
    serial += 1
    return "t%d" % serial


def open_questions(rs):
    ended = {r["body"]["call"] for r in rs if r["type"] == "ended"} | {
        r["body"]["question"] for r in rs if r["type"] == "answer"
    }
    return [r["n"] for r in rs if r["type"] == "question" and r["n"] not in ended and r["body"]["call"] not in ended]


class Trial:
    def __init__(self, chai, number):
        self.c, self.number, self.outbox, self.sent, self.murdered = chai, number, [], {}, set()
        self.labels, self.answered, self.copies = {}, set(), 0
        self.answered_once = {}
        shutil.rmtree(chai.home + "/.local", ignore_errors=True)
        with open(chai.home + "/work/dot.png", "wb") as f:
            f.write(DOT)
        self.effects = chai.home + "/work/effects%d" % number
        write(self.effects, "")
        write(LOG, "")
        self.names = ["s%d" % i for i in range(3)]
        for s in self.names:
            self.outbox.append(("create", dict(session=s, about={"folder": chai.home + "/work"})))
            self.say(s)

    def call(self, depth):
        t, kind = (
            token(),
            random.choice(
                ["bash"] * 4
                + ["background"] * 2
                + ["ledger", "ledger", "subagent", "subagent", "message", "list_subagents", "ask"]
                + ["flood", "picture", "write", "edit", "grep", "find"]
            ),
        )
        if kind in ("bash", "background"):
            pause = random.choice([0, 0.02, 0.2, 0.7] + ([1.5] if kind == "background" else []))
            refused = "echo push --force; " if random.random() < 0.1 else ""
            return tool(
                "bash",
                command=refused
                + "echo start %s >> %s; sleep %.2f; echo end %s >> %s; echo result-of-%s"
                % (t, self.effects, pause, t, self.effects, t),
                **({"background": True} if kind == "background" else {}),
            )
        if kind == "flood":
            # Slowly, so that no harm is done while no Chai is there to end it.
            return tool(
                "bash",
                command="echo start %s >> %s; echo end %s >> %s; while :; do head -c 4096 /dev/zero; sleep 0.01; done"
                % (t, self.effects, t, self.effects),
            )
        if kind == "picture":
            return tool("read", path="dot.png")
        if kind == "write":
            return tool("write", path="w-" + t, content=t)
        if kind == "edit":
            write(self.c.home + "/work/e-" + t, "before " + t)
            return tool("edit", path="e-" + t, edits=[{"oldText": "before", "newText": "after"}])
        if kind == "grep":
            return tool("grep", pattern="nothing-like-this")
        if kind == "find":
            return tool("find", pattern="*.png")
        if kind == "ledger":
            return tool("ledger", path=self.effects, token=t)
        if kind == "subagent" and depth < 2:
            return tool("subagent", task=script("said-" + t, *self.steps(depth + 1)))
        if kind == "ask":
            choices = {"choices": ["yes", "no"]} if random.random() < 0.5 else {}
            return tool("ask", question="q-" + t, **choices)
        if kind == "message":
            return tool("message", to="parent", text=script("answer-" + t))
        return tool("list_subagents")

    def steps(self, depth=0):
        return [
            [self.call(depth) for _ in range(random.choice([1, 1, 2, 3]))]
            for _ in range(random.choice([0, 1, 1, 2, 3]))
        ]

    def say(self, s):
        m = token()
        self.sent[s, m] = False
        more = {}
        if random.random() < 0.2:
            more["when"] = "after"
            counts["follow-ups sent"] += 1
        if random.random() < 0.05:
            more["images"] = [{"type": "image/png", "data": base64.b64encode(DOT).decode()}]
        self.outbox.append(("send", dict(session=s, id=m, text=script("said-" + m, *self.steps()), **more)))

    def run(self, seconds):
        """Goes on for so long, or until Chai ends by itself, and sends what is in the outbox."""
        end = time.time() + seconds
        try:
            k = self.c.connect(max(0.01, seconds))
            while time.time() < end and self.c.p.poll() is None:
                if self.outbox:
                    do, fields = self.outbox[0]
                    try:
                        answer = k.ask(do, wait=max(0.01, end - time.time()), **fields)
                        if do in ("move", "stop", "take-back"):
                            self.answered_once[fields["session"], fields["id"]] = do, fields, answer
                    except RuntimeError as e:
                        # What the user chose need not be possible any more once it arrives.
                        if do in ("create", "send") or not re.search(
                            "at work|gone on|waits for no answer|no place|no such session|no such message|nothing is kept",
                            str(e),
                        ):
                            raise
                        counts["refused: %s" % do] += 1
                    self.outbox.pop(0)
                    if do == "send":
                        self.sent[fields["session"], fields["id"]] = True
                else:
                    time.sleep(0.01)
                    if random.random() < 0.02:
                        self.say(random.choice(self.names))
                    if random.random() < 0.01:
                        self.murder()
                    if random.random() < 0.05:
                        self.disturb(k)
                    self.answer(0.03)
        except (Gone, TimeoutError, OSError):
            pass

    def disturb(self, k):
        s = random.choice(self.c.sessions() or self.names)
        rs = self.c.records(s)
        if not rs:
            return
        what, key = (
            random.choice(
                ["stop"] * 2 + ["move"] * 5 + ["fork", "label", "make-room", "name", "take-back", "send-on", "output"]
            ),
            token(),
        )
        if what == "name":
            self.outbox.append(("name", dict(session=s, id=key, title=key)))
        elif what in ("take-back", "send-on"):
            waiting = [w["id"] for w in k.ask("state", session=s)["waiting"] if w["from"] == "user"]
            if not waiting:
                return
            if what == "take-back":
                self.outbox.append(("take-back", dict(session=s, id=key, message=random.choice(waiting))))
            else:
                more = {"message": random.choice(waiting)} if random.random() < 0.5 else {}
                self.outbox.append(("send-on", dict(session=s, id=key, **more)))
        elif what == "output":
            calls = [r["body"]["call"] for r in rs if r["type"] == "started"]
            if not calls:
                return
            self.outbox.append(("output", dict(session=s, call=random.choice(calls[-3:]))))
        elif what == "stop":
            turns = [r["body"]["turn"] for r in rs if r["type"] == "asked"]
            self.outbox.append(("stop", dict(session=s, id=key, turn=random.choice([None] + turns[-1:] * 3))))
        elif what == "label":
            n = random.choice(rs)["n"]
            self.labels[s, n] = random.choice([key, key, None])
            self.outbox.append(("label", dict(session=s, id=key, on=n, text=self.labels[s, n])))
        elif what == "make-room":
            self.outbox.append(("make-room", dict(session=s, id=key, words="")))
        else:
            tree = Tree(rs)
            at = random.choice([r["n"] for r in rs if r["n"] in tree.up or r["type"] == "message"])
            if what == "move":
                more = {"summary": True} if random.random() < 0.5 else {}
                self.outbox.append(("move", dict(session=s, id=key, to=at, **{"from": tree.end}, **more)))
                if random.random() < 0.7:
                    self.say(s)
            elif self.copies < 3:
                self.copies += 1
                new = "copy%d" % self.copies
                self.outbox.append(("fork", dict(session=s, at=at, new=new)))
        counts[what] += 1

    def answer(self, share):
        """Answers a part of what the user is asked."""
        for s in self.c.sessions():
            if random.random() < share:
                rs = self.c.records(s)
                for q in open_questions(rs):
                    if (s, q) not in self.answered:
                        self.answered.add((s, q))
                        self.outbox.append(
                            ("answer", dict(session=s, question=q, text=random.choice(["yes", "yes", "no"])))
                        )

    def murder(self):
        """Kills a command that is running."""
        pids = [
            os.path.join(d, "pid") for d, _, fs in os.walk(self.c.data + "/calls") if "pid" in fs and "status" not in fs
        ]
        for path in random.sample(pids, min(1, len(pids))):
            try:
                os.killpg(int(os.readlink(path)), signal.SIGKILL)
                self.murdered.add(path)
                counts["commands killed"] += 1
            except (OSError, ValueError):
                pass

    def check(self, k):
        lines = read(self.effects).splitlines()
        started = collections.Counter(l[6:] for l in lines if l.startswith("start "))
        ended = collections.Counter(l[4:] for l in lines if l.startswith("end "))
        may, must, did = collections.Counter(), collections.Counter(), {}
        everything = {s: self.c.records(s) for s in self.c.sessions()}
        for s, rs in everything.items():
            of = lambda type: [r for r in rs if r["type"] == type]
            tree, state = Tree(rs), k.ask("state", session=s)
            copied = max([r["n"] for r in of("forked")] or [0])
            assert [r["n"] for r in rs if r["n"] >= copied] == list(range(max(copied, 1), rs[-1]["n"] + 1)), "numbers"
            assert state["end"] == tree.end and state["n"] == rs[-1]["n"] and state["step"] == "rest", (
                "%s stands elsewhere: %s" % (s, state)
            )
            assert state["spent"] == sum(
                r["body"].get("tokens", 0)
                for r in rs
                if r["n"] > copied and r["type"] in ("reply", "summary", "failed", "tried", "moved")
            ), "%s: spent" % s
            assert state["moving"] is None, "%s: still moving" % s
            keys = collections.Counter(r["key"] for r in of("message"))
            assert all(v == 1 for v in keys.values()), "%s: a message is there twice" % s
            for (to, m), acknowledged in self.sent.items():
                assert to != s or not acknowledged or keys["client:" + m] == 1, "%s: message %s is lost" % (s, m)
            # Each message was shown once, or on each branch that began what it tells of, or it waits.
            taken = collections.Counter(m for r in of("asked") for m in r["body"]["takes"])
            back = {r["body"]["message"] for r in of("taken-back")}
            by = {r["n"]: r for r in rs}
            for r in of("asked"):
                after = [m for m in r["body"]["takes"] if by[m]["body"].get("after")]
                assert not after or r["body"]["takes"] == after and len(after) == 1 and r["body"]["turn"] == r["n"], (
                    "%s: %d took what was to wait for the turn's end" % (s, r["n"])
                )
                counts["follow-ups taken"] += len(after)
            # What waited at a stop is taken only once it has been sent on.
            for r in of("stop"):
                if r["n"] <= copied:
                    continue
                held = {
                    m["n"]
                    for m in of("message")
                    if m["n"] < r["n"] and m["body"]["from"] == "user" and m["n"] not in back
                } - {m for a in of("asked") if a["n"] < r["n"] for m in a["body"]["takes"]}
                for a in of("asked"):
                    for m in set(a["body"]["takes"]) & held if a["n"] > r["n"] else ():
                        assert any(r["n"] < o["n"] < a["n"] and m in o["body"]["messages"] for o in of("sent-on")), (
                            "%s: message %d was taken after a stop without being sent on" % (s, m)
                        )
            # Each move that was asked for happened or did not.
            pending = None
            for r in rs:
                if r["type"] == "move-asked":
                    assert pending is None, "%s: two moves at one time at %d" % (s, r["n"])
                    pending = r["n"]
                elif r["type"] == "move-failed":
                    assert pending, "%s: a move failed that was not asked for at %d" % (s, r["n"])
                    assert r["body"]["why"] == "stopped" or "Chai ended" in r["body"]["why"], r
                    counts["moves with a summary: not done"] += 1
                    pending = None
                elif r["type"] == "moved" and pending:
                    counts["moves with a summary: done"] += 1
                    pending = None
            assert pending is None, "%s: a move that was asked for at %d is lost" % (s, pending)
            shown, begun, on_path = tree.read(tree.end)
            for m in of("message"):
                n, call = m["n"], m["body"].get("call")
                if call:
                    assert taken[n] or n in state["inbox"], "%s: the news %d reached nobody" % (s, n)
                    assert call not in begun or n in on_path or n in state["inbox"], (
                        "%s: the news %d is not told on the branch it is of" % (s, n)
                    )
                else:
                    assert taken[n] + (n in state["inbox"]) + (n in back) == 1, (
                        "%s: message %d was taken %d times, taken back %s, and waits: %s"
                        % (s, n, taken[n], n in back, state["inbox"])
                    )
            assert not state["inbox"] or any(
                r["type"] in ("moved", "forked", "stop", "move-failed")
                or r["type"] == "turn-ended"
                and r["body"]["why"] != "done"
                for r in rs
            ), "%s: something waits for nothing" % s
            for n in {r["n"] for r in rs}:
                tree.read(
                    n
                ) if n in tree.up else None  # no request, move or summary parts a call from its result, on any branch
            want = {}
            for r in of("label"):
                want[r["body"]["on"]] = r["body"].get("text")
            assert {l["on"]: l["text"] for l in state["labels"]} == {n: t for n, t in want.items() if t}, (
                "%s: labels" % s
            )
            counts["labels there"] += len(state["labels"])
            for g in of("turn-ended"):
                if g["body"]["why"] != "done":
                    counts["turn given up: " + g["body"]["why"][:40]] += 1
            calls = {"%d.%d" % (r["n"], i + 1): c for r in of("reply") for i, c in enumerate(calls_of(r["body"]))}
            results = collections.Counter(r["body"]["call"] for r in of("ended"))
            # In a copy the last reply's calls have all their results as well.
            assert all(results[c] == 1 for c in calls), "%s: calls without one result: %s" % (
                s,
                [c for c in calls if results[c] != 1],
            )
            begun_calls = {r["body"]["call"] for r in of("started")}
            yes = collections.defaultdict(list)
            questions = {r["n"]: r for r in of("question")}
            for r in of("answer"):
                q = questions[r["body"]["question"]]
                yes[q["body"]["call"]].append(r["body"]["text"])
                assert r["n"] < [e["n"] for e in of("ended") if e["body"]["call"] == q["body"]["call"]][0], (
                    "an answer after the end"
                )
            assert not open_questions(rs), "a question that nobody has waits"
            for r in of("ended"):
                if r["n"] <= copied:
                    continue
                b, call = r["body"], calls[r["body"]["call"]]
                name, kind, text = "%s %s" % (s, b["call"]), b["outcome"], b["text"]
                if kind == "background":
                    ends = [m for m in of("message") if m["body"].get("call") == b["call"]]
                    assert len(ends) == 1, "%s: its end was told %d times" % (name, len(ends))
                    text = ends[0]["body"]["text"]
                    kind = (
                        "done"
                        if "[exit status 0]" in text
                        else "unknown"
                        if "was killed" in text
                        else "stopped"
                        if "The user stopped this" in text
                        else "failed"
                    )
                counts["%s %s" % (call["name"], b["outcome"])] += 1
                if call["name"] == "ask" and kind == "done":
                    assert yes[b["call"]] == [text], "%s: the answers %s became %s" % (name, yes[b["call"]], text)
                if call["name"] == "subagent" and kind == "done":
                    child = "%s-%s" % (s, b["call"])
                    ch = everything[child]
                    assert sum(1 for r in ch if r["key"] == "subagents:task") == 1, "the task of %s" % child
                    turns = [r for r in ch if r["type"] in ("turn-ended", "moved")]
                    # One that waited for its agents and that the user moved is told of as well.
                    ends = [
                        r
                        for i, r in enumerate(turns)
                        if r["type"] == "turn-ended" or i and turns[i - 1]["body"].get("waits")
                    ]
                    told = [m for m in of("message") if (m["key"] or "").startswith("subagents:%s end " % child)]
                    last = [r for r in ch if r["type"] in ("turn-ended", "moved")][-1]
                    assert ends and not (last["type"] == "turn-ended" and last["body"]["waits"]), (
                        "%s waits for what does not come" % child
                    )
                    assert len(told) == sum(not r["body"].get("waits") for r in ends), (
                        "%s ended and its parent was not told" % child
                    )
                    counts["subagents that reported"] += 1
                arguments, work = call["arguments"], self.c.home + "/work/"
                if call["name"] == "read" and kind == "done":
                    (image,) = b["images"]
                    assert os.path.exists(self.c.data + "/pictures/" + image["file"]), "%s: the picture" % name
                if call["name"] == "write" and kind == "done":
                    assert read(work + arguments["path"]) == arguments["content"], "%s: the file" % name
                cut = "Chai stopped while it changed" in text
                assert call["name"] != "write" or kind != "failed" or cut, "%s: %s" % (name, text)
                if call["name"] == "edit":
                    now = read(work + arguments["path"])
                    token_of = arguments["path"][2:]
                    assert now in ("before " + token_of, "after " + token_of), "%s: edited to %r" % (name, now)
                    assert kind != "done" or now == "after " + token_of, "%s: not edited" % name
                    # The same script on another branch finds the edit done.
                    assert kind != "failed" or cut or "Could not find" in text and now == "after " + token_of, (
                        name,
                        text,
                    )
                assert call["name"] not in ("find", "grep") or kind != "failed", "%s: %s" % (name, text)
                if call["name"] == "find" and kind == "done":
                    assert "dot.png" in text, "%s: %s" % (name, text)
                flood = call["name"] == "bash" and "/dev/zero" in arguments["command"]
                if flood and kind == "failed":
                    assert "its output passed" in text, "%s: %s" % (name, text)
                    counts["floods ended"] += 1
                m = re.search(r"start (t\d+)", json.dumps(call)) if call["name"] == "bash" else None
                t = m.group(1) if m else call["arguments"].get("token")
                if not t:
                    continue
                if "--force" in json.dumps(call):
                    assert b["call"] not in begun_calls or yes[b["call"]] == ["yes"], "%s ran without a yes: %s" % (
                        name,
                        yes[b["call"]],
                    )
                    assert kind != "refused" or yes[b["call"]] == ["no"], "%s was refused with %s" % (
                        name,
                        yes[b["call"]],
                    )
                    counts["commands with a yes" if yes[b["call"]] == ["yes"] else "commands without a yes"] += 1
                # A script can be taken up again on another branch or in a copy, and its command run by a call of each.
                may[t] += b["call"] in begun_calls
                must[t] += kind == "done"
                did.setdefault(t, []).append((name, kind))
                if kind == "done":
                    assert "result-of-" + t in text, "%s: %s" % (name, text)
                elif kind == "unknown":
                    murdered = any("/%s/%s/" % (s, b["call"]) in p for p in self.murdered)
                    assert call["name"] == "ledger" or murdered or "cut off" in text, (
                        "%s: nobody killed this command, and its result is lost: %s" % (name, text)
                    )
                    counts["told as may have run"] += 1
                elif kind == "failed" and not flood:
                    raise AssertionError("%s failed: %s" % (name, text))
                elif kind in ("not run", "refused"):
                    assert b["call"] not in begun_calls, "%s ran, and is told as %s" % (name, kind)
            for r in of("failed"):
                if r["body"]["why"] == "stopped":
                    continue
                raise AssertionError("%s: a request failed: %s" % (s, r["body"]["why"]))
            counts["messages"] += len(keys)
            counts["sessions"] += 1
            for type in ("summary", "moved", "forked", "question", "answer"):
                counts["saved: " + type] += len([r for r in of(type) if r["n"] >= copied])
        for t in started.keys() | may.keys():
            assert must[t] <= started[t] <= may[t] and must[t] <= ended[t], (
                "%s was begun %d and ended %d times, and %d calls may have run it: %s"
                % (t, started[t], ended[t], may[t], did.get(t))
            )
        counts["requests as their branch"] += against_log(lambda s: everything[s], LOG)
        for (s, key), (do, fields, answer) in self.answered_once.items():
            if any(r["key"] == "client:" + key for r in everything[s]):
                again = k.ask(do, **fields)
                compared = {"move": ["place"], "stop": ["stopped"], "take-back": ["text", "taken"]}[do]
                assert [again.get(f) for f in compared] == [answer.get(f) for f in compared], (
                    "%s: %s sent again: %s, at first %s" % (s, do, again, answer)
                )
                counts["answered the same again"] += 1


LOG = ROOT + "/homes/" + NAME + "/requests"
# A picture of one dot.
DOT = base64.b64decode(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="
)


def main():
    c = Chai(NAME, install=False)
    c.lib("ledger", read(TESTS + "/ledger.sls"))
    c.lib("guard", examples()["guard"])
    c.configure(
        "(import (ledger) (guard))\n"
        "(options:set! stand-in:pause 0.004 stand-in:log %s models:window 2500 compaction:keep 300)\n"
        % json.dumps(LOG)
        + "(options:set! sessions:seconds-kept 0.2 tools:most-output 100000)\n"
    )
    kills, number, began = 0, 0, time.time()
    while kills < KILLS:
        number += 1
        write(c.home + "/err", "")
        trial = Trial(c, number)
        try:
            for _ in range(10):
                if sys.platform == "linux" and random.random() < 0.5:
                    c.env.update(
                        LD_PRELOAD=die_so(),
                        DIE_AT="%s:%s:%d"
                        % (
                            (lambda p: (p[0], random.choice(["before", "after"]), random.randint(1, p[1])))(
                                random.choice(POINTS)
                            )
                        ),
                    )
                    c.start()
                    trial.run(2)
                    counts[
                        "ended itself at a system call" if c.p.poll() is not None else "killed at a random moment"
                    ] += 1
                    c.env.pop("LD_PRELOAD"), c.env.pop("DIE_AT")
                else:
                    c.start()
                    trial.run(random.choice([0.1, 0.3, 1, 2]) * random.random() + 0.05)
                    counts["killed at a random moment"] += 1
                c.kill()
                kills += 1
            t = time.time()
            c.start()
            quiet = random.random
            random.random = lambda: 1  # nothing new
            try:
                while (trial.outbox or c.busy()) and time.time() < t + 60:
                    trial.run(0.2)
                    random.random = quiet
                    trial.answer(1)
                    random.random = lambda: 1
            finally:
                random.random = quiet
            c.rest(1)
            restarts.append(time.time() - t)
            trial.check(c.connect())
            said = [
                l
                for l in c.errors().splitlines()
                if l.startswith("! ") and "was at work on" not in l and "no room could be made" not in l
            ]
            assert not said, "it reported: %s" % said[:5]
        except Exception as e:
            print("FAILED in trial %d after %d kills: %s: %s" % (number, kills, type(e).__name__, e), flush=True)
            tell_what_stands(c)
            c.keep()
            c.end()
            sys.exit(1)
        c.kill()
    c.remove()
    print(
        "PASSED %d kills in %d trials, %.0f s; longest way to rest %.1f s"
        % (kills, number, time.time() - began, max(restarts))
    )
    for k, v in sorted(counts.items()):
        print("  %5d %s" % (v, k))


main()
