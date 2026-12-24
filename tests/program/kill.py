"""Kills the program, its commands and a client that has tools at random, during sessions that do everything at once, moves,
deletes and reboots among them. Half the time the program ends itself, at a system call that writes. It ends at the first
trial with a problem and keeps its folder, with what the client sent in client.jsonl. kill.py SEED KILLS [FAULTS]"""
import collections, random, re, sqlite3, traceback
from chai import *
from branch import IN_TREE, Tree, against_log, calls_of

SEED, KILLS = int(sys.argv[1]), int(sys.argv[2])
FAULTS = float(sys.argv[3]) if len(sys.argv) > 3 else 0.04
random.seed(SEED)
# What the program does at these: fdatasync saves records, and the others write files and start commands. Most fall well after
# the start, which has some of its own.
POINTS = [("fdatasync", 200)] * 5 + [("fsync", 12), ("rename", 6), ("write", 40), ("mkdir", 40), ("posix_spawnattr_init", 8), ("posix_spawnattr_destroy", 8), ("unlink", 30)]
WHENS = ["before", "after", "half"]
ACCOUNTS = [{"provider": "claude", "model": "claude-opus-5-6"}, {"provider": "gpt", "model": "gpt-5.6"}, {"provider": "zai", "model": "glm"},
            {"provider": "expiring", "model": "claude-sonnet-5-6"}]
# The last two may not run every command.
AGENTS = ["chai", "chai", "plan", {"name": "careful", "rules": [{"action": "bash", "pattern": "*denied*", "effect": "deny"}]}]
counts, problems, windows = collections.Counter(), [], collections.Counter()
serial = 0


def problem(text):
    problems.append(text)
    print("PROBLEM", text, flush=True)


def die_at():
    name, most = random.choice(POINTS)
    return "%s:%s:%d" % (name, random.choice(WHENS if name == "write" else WHENS[:2]), random.randint(1, most))


def said_in(r):
    return json.loads(text_of(r["body"]["parts"]).split("\n\nThe task:\n")[-1])


def rests(v):
    """At rest, with nothing that goes on."""
    return idle(v) and not v.state["work"]


# An agent that goes on with its parent's conversation; and, as a script cannot know the names of the agents that a session has
# started, "?" for the last of them.
INIT = """(import (chai engine client-tools))
(client-patience '(1500 . 1500))
(define-agent "second" [text "You are the second."] [context 'parent])
(register-hook! 'call-arguments "again"
  (lambda (call)
    (and (equal? (call-argument call "again") "?")
         (let* ([session (call-session call)] [children (session-children session)] [n (+ 1 (string-length (session-id session)))])
           (define name (if (null? children) "none" (let ([id (session-id (car (reverse children)))]) (substring id n (string-length id)))))
           (cons (cons "again" name) (remp (lambda (a) (equal? (car a) "again")) (call-arguments call)))))))"""


def token():
    global serial
    serial += 1
    return "t%d" % serial


def mode_at(rows, n):
    """What was chosen since the agent was, then what the agent has, what was chosen before, and what the session began with."""
    configured, chosen, by_hand, agents = "allow", None, False, None
    for r in rows:
        if r["n"] < n and r["type"] == "settings":
            settings = r["body"]["settings"]
            if r["body"]["layer"] == "configured":
                configured = settings.get("mode") or configured
                continue
            if "agent" in settings:
                agents, by_hand = (settings["agent"] or {}).get("mode"), False
            if "mode" in settings:
                chosen, by_hand = settings["mode"], True
    return (by_hand and chosen) or agents or chosen or configured


def agent_at(rows, n):
    chosen = [r["body"]["settings"]["agent"] for r in rows if r["n"] < n and r["type"] == "settings" and r["body"]["layer"] == "chosen" and "agent" in r["body"]["settings"]]
    return (chosen or [None])[-1] and chosen[-1].get("name")


class Trial:
    def __init__(self, agent, number):
        self.a, self.number = agent, number
        self.work = os.path.join(agent.work, "w%d" % number)
        os.mkdir(self.work)
        self.effects = os.path.join(self.work, "effects")
        open(self.effects, "w").close()
        self.shared = os.path.join(self.work, "shared")
        open(self.shared, "w").write("".join("slot %d free\n" % i for i in range(300)))
        self.slots, self.edits = iter(range(300)), {}
        self.control = os.path.join(self.work, "control")
        self.offers, self.views, self.accepted, self.settings = {}, {}, {}, {}
        self.outbox, self.busy, self.answered, self.disturbing = [], True, set(), True
        self.always, self.saved = {}, []
        self.wants, self.moves, self.forks, self.told, self.cut_off = {}, [], [], {}, set()
        self.begun = {}  # what was begun without a model: its token, and the session
        for i in range(3):
            s = "s%d-%d" % (number, i)
            self.views[s] = View()
            self.settings[s] = random.choice(ACCOUNTS)
            self.outbox.append(("create", dict(session=s, folder=self.work, settings=self.settings[s])))
            self.say(s, first=True)
        self.offer()
        self.client = None
        self.tools = None
        self.start_tools()

    def start_tools(self):
        self.tools = subprocess.Popen([sys.executable, os.path.join(HERE, "toolclient.py"), self.a.socket, self.control, self.effects],
                                      stdin=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

    def offer(self):
        tools = [{"name": n, "description": "version %d" % random.randrange(2), "parameters": {"type": "object"}} for n in ("eval", "jump") if random.random() < 0.8]
        s = random.choice(list(self.views))
        self.offers[s] = tools
        with open(self.control + ".new", "w") as f:
            json.dump(self.offers, f)
        os.rename(self.control + ".new", self.control)

    def a_call(self, depth):
        t = token()
        kind = random.choice(["bash"] * 4 + ["edit", "edit", "ledger", "eval", "eval", "ask", "read", "subagent", "subagent", "subagent", "again", "work", "missing"])
        if kind == "bash":
            approve = random.choice([" #approve", " #approve", "; : denied"] + [""] * 9)
            more = {"background": True} if random.random() < 0.35 else {}
            return tool("bash", **more, command="echo start %s >> %s; echo working; sleep %.2f; echo end %s >> %s; echo result-of-%s%s"
                        % (t, self.effects, random.choice([0, 0.01, 0.05, 0.2] + ([0.6, 1.2] if more else [])), t, self.effects, t, approve), token=t)
        if kind == "edit":
            slot = next(self.slots, None)
            if slot is None:
                return tool("read", path=self.shared)
            self.edits[t] = slot
            return tool("edit", path=random.choice([self.shared, "~/../work/w%d/shared" % self.number]), old="slot %d free\n" % slot, new="slot %d %s\n" % (slot, t), token=t)
        if kind == "ledger":
            return tool("ledger", line=t, token=t)
        if kind == "eval":
            return tool("eval", token=t)
        if kind == "ask":
            return tool("ask", questions=[{"text": "Which?"}], **({"parent": True} if depth and random.random() < 0.6 else {}))
        if kind in ("subagent", "again") and depth < 1:
            more = {"again": "?"} if kind == "again" else {"agent": "second"} if random.random() < 0.4 else {}
            return tool("subagent", task=script(token(), *self.steps(depth + 1)), **more, **({"background": True} if random.random() < 0.5 else {}))
        if kind == "work":
            return tool("work", **random.choice([{"action": "list"}, {"action": "wait", "seconds": 0.3}, {"action": "read", "work": "bash-1"}, {"action": "stop", "work": "bash-2"},
                                                 {"action": "wait", "work": "subagent-1", "seconds": 1}]))
        if kind == "missing":
            return tool("nothing", x=1)
        return tool("read", path=self.shared)

    def steps(self, depth=0):
        return [[self.a_call(depth) for _ in range(random.choice([1, 1, 2, 3]))] for _ in range(random.choice([0, 1, 1, 2, 3]))]

    def say(self, s, first=False):
        more = {}
        if not first and random.random() < 0.12:
            more["refuse"] = True
        if not first and random.random() < 0.12:
            more["overflow"] = True
        m = token()
        self.outbox.append(("send", dict(session=s, text=script(m, *self.steps(), words=random.choice([5, 10, 40]), **more), request=m,
                                         mode="follow-up" if first else random.choice(["steer", "follow-up"]))))

    def disturb(self):
        s = random.choice(list(self.views))
        v = self.views[s]
        what = random.choice(["say"] * 6 + ["take-back", "delete", "cancel", "cancel", "compact", "reload", "switch", "switch", "offer", "offer", "fork", "tools", "name", "agent", "agent", "mode", "mode", "hide", "hide", "stop-work", "background", "background"] + ["begin"] * 4 + ["move"] * 7 + ["label"])
        counts[what] += 1
        if what == "say":
            self.say(s)
        elif what == "take-back":
            self.outbox.append(("take-back", dict(session=s, request=token())))
        elif what == "delete" and len(self.views) > 2 and random.random() < 0.5:
            self.outbox.append(("delete", dict(session=s)))
        elif what == "cancel" and v.state and v.state["open"]:
            self.outbox.append(("cancel", dict(session=s, turn=v.state["turn"])))
        elif what == "begin":
            t = token()
            command = "echo start %s >> %s; echo working; sleep %.2f; echo end %s >> %s; echo result-of-%s" % (t, self.effects, random.choice([0, 0.05, 0.3, 1.2]), t, self.effects, t)
            self.outbox.append(("test/begin", dict(session=s, tool="bash", arguments={"command": command, "token": t}, request=t,
                                                   end=random.choice(["starts-turn", "joins-next", "shown"]), **random.choice([{"user": True}, {"user": True}, {}]))))
        elif what in ("compact", "reload"):
            self.outbox.append((what, dict(session=s, request=token())))
        elif what == "switch":
            self.outbox.append(("settings", dict(session=s, settings=random.choice(ACCOUNTS), request=token())))
        elif what == "agent":
            self.outbox.append(("settings", dict(session=s, settings={"agent": random.choice(AGENTS)}, request=token())))
        elif what == "mode":
            self.outbox.append(("settings", dict(session=s, settings={"mode": random.choice(["allow", "ask", "ask", None])}, request=token())))
        elif what == "name":
            self.outbox.append(("settings", dict(session=s, settings={"name": token()}, request=token())))
        elif what == "offer":
            self.offer()
        elif what == "move":
            self.wants[s] = dict(summary=random.random() < 0.4)
            if v.state and v.state["open"] and random.random() < 0.6:
                self.outbox.append(("cancel", dict(session=s, turn=v.state["turn"])))
        elif what == "stop-work" and v.state and v.state["work"]:
            self.outbox.append(("stop-work", dict(session=s, **random.choice([{}, {"work": random.choice(v.state["work"])["work"]}]))))
        elif what == "background" and v.state and [x for x in v.state["calls"] if x["status"] == "started"]:
            self.outbox.append(("send-to-background", dict(session=s, call=random.choice([x for x in v.state["calls"] if x["status"] == "started"])["id"])))
        elif what == "hide" and v.state and not v.state["open"] and v.records:
            shown = [x[3] for x in Tree(v.records).shown(v.state["end"]) if x[0] in ("user", "assistant", "result")]
            shown = [i for i in shown if {r["id"]: r["type"] for r in v.records}[i] in ("user-message", "message", "tool-result")]
            if shown:
                self.outbox.append(("hide", dict(session=s, records=random.sample(shown, min(len(shown), random.choice([1, 1, 2]))), request=token())))
        elif what == "label" and v.records:
            r = random.choice(v.records)
            self.outbox.append(("label", dict(session=s, id=r["id"], request=token(), **random.choice([{}, {"text": token()}, {"text": token()}]))))
        elif what == "fork" and len(self.views) < 6:
            tree = Tree(v.records)
            at = [r["id"] for r in v.records if tree.place(r["id"]) and (r["type"] in IN_TREE or r["type"] == "user-message")]
            if at:
                new, at = "f%d-%s" % (self.number, token()), random.choice(at)
                self.outbox.append(("fork", dict(session=s, at=at, to=new)))
                self.forks.append((s, at, new))
                self.views[new] = View()
                self.say(new)
        elif what == "tools":
            self.tools.kill()
            self.tools.wait()
            self.start_tools()
            counts["tool client killed"] += 1

    def move_on(self):
        """Moves the sessions that are to be moved and are at rest: to anything the user can see, on any branch."""
        for s in list(self.wants):
            v = self.views[s]
            if v.state and v.records and v.state["end"] == v.records[0]["id"] and idle(v):
                del self.wants[s]  # nothing was ever said in it
                continue
            if not (v.state and s in self.watched and (idle(v) or "what was sent meanwhile waits" in v.state.get("reason", "")) and v.state["through"] == len(v.records) and v.state.get("end")):
                continue
            tree, want = Tree(v.records), self.wants.pop(s)
            old_ends = [r["body"]["from"] for r in v.records if r["type"] == "moved" and r["body"]["from"] in tree.by]
            to = random.choice(old_ends) if old_ends and random.random() < 0.4 else \
                random.choice([r["id"] for r in v.records if r["type"] in IN_TREE or (r["type"] == "user-message" and tree.place(r["id"]))])
            if not tree.place(to):
                continue
            m = dict({"session": s, "to": to, "from": v.state["end"], "request": token()}, **({"summary": True, "instructions": random.choice(["Be brief."] * 3 + ["MOCK:fail", "MOCK:cut"])} if want["summary"] else {}))
            self.outbox.append(("move", m))
            if random.random() < 0.8:
                self.say(s)

    def respond(self, s, state):
        """Answers what a session, or a child of it, waits for."""
        for q in state.get("requests", []):
            # A question for the agent that began this one is left to that, but not for ever.
            if q.get("to") == "parent" and (self.disturbing or random.random() < 0.7):
                continue
            if (s, q["id"]) not in self.answered:
                self.answered.add((s, q["id"]))
                scopes = ["once"] + (["session"] if "resources" in q else []) + (["always"] if "proposed" in q else [])
                answer = {"answers": {"answer" if q.get("to") else "1": "blue"}} if q["kind"] == "question" else random.choice([{"value": "allow", "scope": random.choice(scopes)}] * 3 + [{"value": "deny"}])
                self.outbox.append(("answer", dict(session=s, id=q["id"], request=token(), **answer)))
                if answer.get("scope") == "always":
                    self.always[s, q["id"]] = q["proposed"]
        why = state.get("reason", "")
        if ("restarted" in why or "crashed" in why) and s in self.views and len(self.views) > 2 and random.random() < 0.3:
            self.outbox.append(("delete", dict(session=s)))
            return
        if state["activity"] == "waiting" and any(x in why for x in ("not known", "crashed", "restarted", "what was sent meanwhile waits")):
            key = (s, "go on", state.get("through", state.get("turn")), why)
            if "through" not in state or key not in self.answered:
                self.answered.add(key)
                self.outbox.append(("continue", dict(session=s, turn=state["turn"], request=token())) if "meanwhile" not in why or random.random() < 0.6 else ("take-back", dict(session=s, request=token())))
                counts["continue: " + why[:20]] += 1
        for child in state.get("children", []):
            self.respond(child["session"], child)

    def runs_elsewhere(self, t):
        """Whether a session that is there began this command itself. A fork can ask the model again from a message that it has
        from another session, and so run what looks the same. What it only has a copy of is still the other's."""
        for s in self.a.sessions():
            rows = self.a.records(s)
            copied = max([r["n"] for r in rows if r["type"] == "forked"] or [0])
            called = {id for r in rows for id, call in calls_of(r).items() if re.search(r"echo start %s " % t, json.dumps(call))}
            if any(r["type"] == "tool-started" and r["n"] > copied and r["body"]["call"] in called for r in rows):
                return True
        return False

    def forget(self, s):
        """A session that is deleted. What it was running must not go on."""
        lines = open(self.effects).read().splitlines()
        records = self.views[s].records
        copied = max([r["n"] for r in records if r["type"] == "forked"] or [0])
        # What a fork only copied is run by the session that it is a copy of, which goes on.
        said = set(re.findall(r"echo start (t\d+)", json.dumps([r for r in records if r["n"] > copied])))
        begun = {l[6:] for l in lines if l.startswith("start ")}
        self.cut_off |= {t for t in begun if t.split("x")[0] in said and "end " + t not in lines and not self.runs_elsewhere(t)}
        calls = self.a.data + "/calls"
        if [f for f in (os.listdir(calls) if os.path.isdir(calls) else []) if f.split(".")[0] == s]:
            problem("%s was deleted, and left a folder for its calls" % s)
        of = lambda params: params["session"].split(".")[0] == s
        # The copies of it that were still to be made will never be there.
        copies = [p["to"] for m, p in self.outbox[1:] if m == "fork" and of(p)]
        self.outbox[1:] = [(m, p) for m, p in self.outbox[1:] if not of(p)]
        for copy in copies:
            self.forget(copy)
        self.accepted = {k: n for k, n in self.accepted.items() if k[0] != s}
        self.begun = {t: of for t, of in self.begun.items() if of != s}
        self.forks = [f for f in self.forks if s not in (f[0], f[2])]
        for d in (self.views, self.wants, self.offers, self.told):
            d.pop(s, None)
        self.watched.discard(s)

    def met_later(self):
        """A later program was here, and left records that this one does not know and may ignore."""
        if not self.a.sessions():
            return
        db = sqlite3.connect(self.a.data + "/sessions.db", isolation_level=None, timeout=20)
        for s in random.sample(list(self.views), 1):
            rows = db.execute("SELECT n, id, parent, type FROM record WHERE session = ? ORDER BY n", (s,)).fetchall() if db.execute("SELECT 1 FROM sqlite_schema").fetchall() else []
            if rows:
                end = [r for r in rows if r[2] or r[0] == 1][-1][1]
                parent = random.choice([None, end])
                db.execute("INSERT INTO record VALUES (?, ?, ?, ?, ?, 7, 'ignore', 5, NULL, '{\"x\": 1}')",
                           (s, rows[-1][0] + 1, "%016x" % random.getrandbits(64), parent, "later-in-the-tree" if parent else "later"))
                counts["records of a later program"] += 1
        db.close()

    def rebooted(self):
        """The machine was started again, and what had just been made for a command need not be on the disk."""
        for folder, _, files in os.walk(os.path.join(self.a.data, "calls")):
            if "pid" in files and random.random() < 0.5:
                for name in random.choice([["output"], ["claim"], ["output", "claim"]]):
                    path = os.path.join(folder, name)
                    if os.path.exists(path):
                        os.rmdir(path) if name == "claim" else os.remove(path)
        ids = self.a.reboot()
        if ids:
            for v in self.views.values():
                for r in v.records:
                    if r["type"] in ("tool-started", "work-started"):
                        r["body"] = json.loads(json.dumps(r["body"]).replace(*ids))
            counts["reboots"] += 1

    def note(self, what, value):
        with open(self.a.base + "/client.jsonl", "a") as f:
            f.write(json.dumps([self.number, round(time.time(), 3), what, value]) + "\n")

    def flush(self):
        while self.outbox:
            method, params = self.outbox[0]
            try:
                self.note(method, params)
                result = self.client.call(method, **params)
                self.note("->", result)
                if method == "send":
                    self.accepted[params["session"], params["request"]] = result["n"]
                if method == "move":
                    self.moves.append((params, result))
                    counts["moved " + result["moved"]] += 1
                counts["did " + method] += 1
                if method == "answer" and params.get("scope", "once") != "once":
                    counts["answers for " + params["scope"]] += 1
                    if params["scope"] == "always":
                        self.saved.append(self.always[params["session"], params["id"]])
                if method == "delete":
                    self.forget(params["session"])
                if method == "test/begin":
                    self.begun[params["request"]] = params["session"]
            except Refused as e:
                self.note("refused", e.args)
                if method == "move" and e.args[0] in (3, 6):
                    self.wants[params["session"]] = dict(summary="summary" in params)
                elif method == "test/begin" and "user" not in params and re.search("needs the user's approval|does not allow this", e.args[1]):
                    pass
                elif e.args[0] not in ((3, 6) if method in ("delete", "hide") else (3,)):
                    problem("%s %s refused: %s" % (method, params, e.args))
                counts["refused " + method] += 1
            self.outbox.pop(0)

    def run(self, until, disturb):
        """Plays the user until the time, or until all is at rest when nothing more is to be done."""
        self.disturbing = disturb
        try:
            if not self.client:
                self.client = self.a.client()
                self.watched = set()
            last = 0
            while time.time() < until:
                self.flush()
                self.move_on()
                for s, v in self.views.items():
                    if s not in self.watched:
                        try:
                            r = self.client.call("watch", session=s, **v.place())
                            if r["from"] != len(v.records):
                                problem("%s: told to start again from %d at %d" % (s, r["from"], len(v.records)))
                            self.watched.add(s)
                            v.live, v.state = {}, None  # both last as long as the connection
                        except Refused:
                            pass
                try:
                    m = self.client.note(0.01)
                    s = m.get("params", {}).get("session")
                    if s in self.views:
                        self.views[s].take(m)
                        if m["method"] == "state":
                            self.respond(s, m["params"]["state"])
                except TimeoutError:
                    if not disturb and not self.outbox and not self.wants and all(v.state and rests(v) for v in self.views.values()):
                        # What was just sent may not have reached the views yet.
                        if any((lambda t: t["activity"] != "idle" or t["work"] or t["through"] != len(v.records))(self.client.call("state", session=s)) for s, v in self.views.items()):
                            continue
                        for s in self.views:
                            self.told[s] = [self.pages(s), self.client.call("tree", session=s), self.client.call("state", session=s)]
                        return True
                if time.time() - last > 1 and not disturb:  # a child's wait can look the same twice
                    last = time.time()
                    for s, v in self.views.items():
                        if v.state:
                            self.respond(s, v.state)
                if disturb and random.random() < 0.15:
                    self.disturb()
        except Gone:
            self.client = None
            return False
        return False

    def pages(self, s):
        records, more = [], {}
        while True:
            page = self.client.call("history", session=s, limit=random.choice([5, 50, 500]), **more)
            records = page["records"] + records
            if "before" not in page:
                return records
            more = {"end": page["before"]}

    def kill(self):
        groups = []
        if random.random() < 0.25:
            for folder, _, files in os.walk(os.path.join(self.a.data, "calls")):
                try:
                    if "status" in files and not open(folder + "/status").read().strip():
                        groups.append(int(open(folder + "/pid").read()))
                except (ValueError, FileNotFoundError):  # Chai still runs, and takes the folder of a call that has ended
                    pass
        self.a.process.send_signal(signal.SIGKILL)
        for g in groups:
            try:
                os.killpg(g, signal.SIGKILL)
                counts["command killed"] += 1
            except (ProcessLookupError, PermissionError):
                pass
        self.a.process.wait()
        self.client = None
        for s in self.a.sessions():
            if s.split(".")[0] in self.views:
                rows = self.a.records(s)
                windows[rows[-1]["type"]] += 1

    def check(self):
        for name in os.listdir(self.work):
            if name.endswith(".new"):
                problem("%s is left" % name)
        lines = collections.Counter(open(self.effects).read().splitlines())
        ledger = collections.Counter(l.split()[1] for l in open(self.work + "/ledger").read().splitlines()) if os.path.exists(self.work + "/ledger") else {}
        shared = dict(l.split(" ")[1:] for l in open(self.shared).read().splitlines())
        log = [e for e in self.a.vendor.entries() if e.get("session", "?").split(".")[0] in self.views]
        for e in log:
            if e.get("verdict") == "invalid":
                problem("%s: %s refused a request: %s" % (e["session"], e["account"], e["rule"]))
        for t, n in lines.items():
            if n > 1:
                problem("%s happened %d times" % (t, n))
        for t in self.cut_off:
            if lines["end " + t]:
                problem("%s went on after its session was deleted" % t)
        for t, n in ledger.items():
            if n > 1:
                problem("the ledger has %s %d times" % (t, n))
        path = self.a.settings + "/allowed.rules"
        allowed = open(path).read() if os.path.exists(path) else ""
        for proposed in self.saved:
            for r in proposed["rules"]:
                if '  "%s %s": allow\n' % (r["action"], r["pattern"]) not in allowed or '"%s":\n' % proposed["folder"] not in allowed:
                    problem("a rule that was to hold for always is not saved: %s" % r)
        for s in self.a.sessions():
            if s.split(".")[0] in self.views:
                counts["sessions"] += 1
                self.check_session(s, lines, ledger, shared, [e for e in log if e["session"] == s], log)
                if s in self.told:
                    self.check_moves(s)
        for f in self.forks:
            self.check_fork(*f)
        for t, s in self.begun.items():
            if sum(r["type"] == "work-begun" and r["body"]["arguments"]["token"] == t for r in self.a.records(s)) != 1:
                problem("%s: what was begun as %s is not there once" % (s, t))
        for (s, id), n in self.accepted.items():
            r = self.a.records(s)[n - 1]
            if r["type"] != "user-message" or said_in(r)["id"] != id:
                problem("%s: the accepted message %s is not record %d" % (s, id, n))

    def check_moves(self, s):
        """Each move the user was told of was made, once, to where he chose; and what a client is told of the tree is so."""
        rows, bad = self.a.records(s), lambda text: problem("%s: %s" % (s, text))
        tree, own = Tree(rows), max([r["n"] for r in rows if r["type"] == "forked"] or [0])
        plain = [r for r in rows if r["type"] == "moved" and r["n"] > own and "asked" not in r["body"]]
        asked = [r for r in rows if r["type"] == "summary-asked"]
        told = collections.Counter()
        for params, result in self.moves:
            if params["session"] != s:
                continue
            place = tree.place(params["to"])
            told[result["moved"]] += 1
            if not place:
                bad("a move to %s was accepted" % params["to"])
                continue
            if [m["id"] for m in result["messages"]] != place[1] or any(m["parts"] != tree.by[m["id"]]["body"]["parts"] for m in result["messages"]):
                bad("a move gave back the wrong text")
            if result["moved"] == "nowhere":
                if not tree.same(params["from"], place[0]):
                    bad("a move that was needed was not made")
            elif result["moved"] == "now":
                made = len([r for r in plain if r["parent"] == place[0] and
                            (r["body"]["from"] == params["from"] or tree.by.get(r["body"]["from"], {}).get("parent") == place[0])])
                if not made:
                    bad("a move %s: %s" % ("left an end the user had not seen" if any(r["parent"] == place[0] for r in plain) else "was lost", params))
            elif result["moved"] == "after-summary":
                of = [r for r in asked if r["body"]["to"] == place[0] and tree.by.get(params["from"], {"n": 1e9})["n"] < r["n"]]
                if not of:
                    bad("a move with a summary was lost: %s" % params)
        for x in plain:
            if any(r["body"]["from"] == x["id"] and r["parent"] == x["parent"] for r in plain):
                bad("the move of %d was made twice" % x["n"])
        if told["now"] != len(plain) or told["after-summary"] != len(asked):
            bad("moves %s were made %d and %d times" % (dict(told), len(plain), len(asked)))
        for r in asked:
            end = next((x for x in rows[r["n"]:] if x["type"] in ("moved", "turn-ended")), None)
            if end is None or (end["type"] == "moved") != (end["body"].get("reason") is None) or end["body"].get("reason") == "done" \
                    or (end["type"] == "moved" and (end["parent"] != r["body"]["to"] or not end["body"].get("summary"))):
                bad("the move asked for in %d ended with %s" % (r["n"], end))
            counts["move with a summary: " + (end["body"].get("reason") or "made")] += 1
        for r in rows:
            if r["type"] in ("moved", "forked") and r["n"] > own:
                after = [x for x in rows if tree.by[r["parent"]]["n"] < x["n"] < r["n"]]
                changed = any(x["type"] in ("tool-started", "work-begun") or (x["n"] <= own and x["type"] in ("moved", "forked") and x["body"].get("told")) for x in after)
                if changed != ("not changed back" in r["body"].get("told", "")):
                    bad("moved %d told the model %s of files" % (r["n"], "nothing" if changed else "needlessly"))
        counts["branches"] += len({r["id"] for r in rows if r["type"] in IN_TREE} - {r.get("parent") for r in rows})
        history, drawn, state = self.told[s]
        if history != tree.branch():
            bad("history is not the branch")
        if state.get("end") != tree.end or drawn.get("end") != tree.end:
            bad("the end is not where it is said to be")
        choose = {n["id"]: n for n in drawn["nodes"]}
        labels = {}
        for r in rows:
            if r["type"] == "label":
                labels[r["body"]["on"]] = r["body"].get("text")
            if r["type"] in ("message", "tool-result") and r["id"] not in choose:
                bad("the tree lacks %s %d" % (r["type"], r["n"]))
        if {k: v for k, v in labels.items() if v and k in choose} != {k: n["label"] for k, n in choose.items() if "label" in n}:
            bad("the tree's labels are wrong")
        for n in drawn["nodes"]:
            above = {r["id"] for r in tree.branch(n["id"] if tree.by[n["id"]]["type"] in IN_TREE else next(r["id"] for r in rows if n["id"] in r["body"].get("takes", [])))}
            if n.get("parent") and n["parent"] not in above:
                bad("a node hangs from another branch")
        spent = collections.Counter()
        for r in rows:
            b = r["body"]
            for u in [(b.get("reply") or {}).get("usage"), b.get("usage") if r["type"] in ("moved", "context-opened") else None] + (b.get("spent") or []):
                if u and r["n"] > own:
                    spent["input"] += u.get("uncached") or 0
                    spent["output"] += u.get("output") or 0
        if (sum(x["uncached"] for x in state["spent"]), sum(x["output"] for x in state["spent"])) != (spent["input"], spent["output"]):
            bad("what was spent is wrong: %s, %s" % (state["spent"], spent))

    def check_fork(self, s, at, new):
        """A fork has the branch it was made from and nothing of another."""
        if new not in self.a.sessions():
            return
        rows, original, bad = self.a.records(new), Tree(self.a.records(s)), lambda text: problem("%s: %s" % (new, text))
        forked = next(r for r in rows if r["type"] == "forked" and r["body"]["from"] == s)
        place = original.place(at)[0]
        body = lambda rs: [(r["id"], r.get("parent"), r["type"], r["body"]) for r in rs]
        copied = [r for r in rows if r["n"] < forked["n"]]
        path = original.path(place)
        if forked["parent"] != place or body(r for r in copied if r["type"] in IN_TREE) != body(path):
            bad("the fork is not the branch it was made from")
        if {r["id"] for r in copied if r["type"] == "user-message"} != {m for r in path for m in r["body"].get("takes", [])}:
            bad("the fork has other messages than its branch took")
        there = {r["id"] for r in copied}
        if any(r["type"] in ("cancel", "continue", "resumed", "taken-back", "summary-asked", "context-asked") or (r["type"] == "label" and r["body"]["on"] not in there) for r in copied):
            bad("the fork has what is the original's own")

    def check_told(self, rows, tree, fork, bad):
        """The model was told of each end once, on each branch that shows the start, before anything else that it was asked there."""
        ended = {r["body"]["work"]: r for r in rows if r["type"] == "work-ended"}
        for r in rows:
            if r["type"] == "model-started" and r["body"]["purpose"] == "reply" and r["n"] > fork:
                path = tree.path(r["id"])
                told = collections.Counter(p["body"]["news"] for p in path if p["type"] == "work-told")
                if any(n > 1 for n in told.values()):
                    bad("request %d has news twice" % r["n"])
                for p in path:
                    e = p["type"] == "tool-result" and p["n"] > fork and ended.get(p["body"].get("work"))
                    # What ends while the request is made up is told with the next.
                    if e and e["n"] < path[-2]["n"] and path[-2]["type"] != "work-told" and not told[e["id"]]:
                        bad("request %d was not told that %s had ended" % (r["n"], e["body"]["work"]))
        counts["news"] += sum(r["type"] == "work-told" for r in rows)

    def check_begun(self, rows, tree, fork, lines, bad):
        """What no call began ran once at most, has one end, and the model was told of that once, before anything else it was asked."""
        ended, told = collections.defaultdict(list), collections.defaultdict(list)
        for r in rows:
            if r["type"] == "work-ended":
                ended[r["body"]["work"]].append(r)
            if r["type"] == "work-told" and r["n"] > fork:
                told[r["body"]["work"]].append(r)
        for r in rows:
            if r["type"] != "work-begun":
                continue
            work, token, ends = r["body"]["work"], r["body"]["arguments"]["token"], ended[r["body"]["work"]]
            if len(ends) != 1:
                bad("%s, which no call began, ended %d times" % (work, len(ends)))
                continue
            ran, outcome = (lines["start " + token], lines["end " + token]), ends[0]["body"]["outcome"]
            counts["begun by no call: " + outcome] += 1
            if outcome == "done" and (ran != (1, 1) or "result-of-" + token not in text_of(ends[0]["body"]["parts"])):
                bad("%s, which no call began, is done and ran %d/%d" % (work, *ran))
            if not any(x["type"] == "work-started" and x["body"]["work"] == work for x in rows) and ran != (0, 0):
                bad("%s, which no call began, ran without a record of it" % work)
            if len(told[work]) > (r["body"]["end"] != "shown"):
                bad("%s, which no call began, was told %d times" % (work, len(told[work])))
            for x in rows:
                if r["body"]["end"] != "shown" and x["type"] == "model-started" and x["body"]["purpose"] == "reply" and x["n"] > ends[0]["n"]:
                    before = tree.path(x["id"])[-2]
                    if ends[0]["n"] < before["n"] and before["type"] != "work-told" and not any(y["n"] < x["n"] for y in told[work]):
                        bad("request %d was not told that %s, which no call began, had ended" % (x["n"], work))
                    break

    def check_session(self, s, lines, ledger, shared, log, whole):
        rows = self.a.records(s)
        tree = Tree(rows)
        for text in tree.problems():
            problem("%s: %s" % (s, text))
        wrong, after_moves, compared = against_log(rows, log, whole)
        for text in wrong:
            problem("%s: %s" % (s, text))
        counts["requests after a move that go on"] += after_moves
        counts["requests that go on"] += compared
        bad = lambda text: problem("%s: %s" % (s, text))
        counts["records"] += len(rows)
        if [r["n"] for r in rows] != list(range(1, len(rows) + 1)):
            bad("a number is missing")
        if s in self.views:
            v = self.views[s]
            if v.records != rows:
                bad("the client's records are not the store's")
            for p in v.problems:
                bad("the client: " + p)
            if v.live:
                bad("live text is left: %s" % list(v.live))
        fork = max([r["n"] for r in rows if r["type"] == "forked"] or [0])
        # Every message was shown to the model once, or taken back; and was answered once, unless its turn did not get to it.
        said = {r["id"]: said_in(r)["id"] for r in rows if r["type"] == "user-message"}
        taken = collections.Counter(n for r in rows if r["type"] == "model-started" for n in r["body"]["takes"])
        back = collections.Counter(n for r in rows if r["type"] in ("taken-back", "cancel") for n in r["body"]["messages"])
        acked = collections.Counter()
        acks = {}
        on_path = {None: (frozenset(), frozenset())}  # what was taken and what was answered up to a record of the tree
        for r in rows:
            if r["type"] not in IN_TREE:
                continue
            shown, answered = on_path[r.get("parent")]
            shown |= {said[m] for m in r["body"].get("takes", [])}
            if r["type"] == "message" or (r["type"] == "message-abandoned" and r["body"]["failure"]["kind"] == "cancelled"):
                for p in (r["body"].get("reply") or {"parts": []})["parts"]:
                    if p["type"] == "text" and p["text"].startswith("ack:") and ";" in p["text"]:
                        now = {x for x in p["text"][4:p["text"].index(";")].split(",") if x}
                        acked.update(now)
                        if now & answered:
                            bad("messages %s were answered twice on one branch" % (now & answered))
                        if now - shown:
                            bad("messages %s were answered on a branch that does not have them" % (now - shown))
                        answered |= now
                        acks[r["id"]] = now
            if r["type"] == "hidden":  # what a removed reply answered is open again
                answered -= {m for i in r["body"]["records"] for m in acks.get(i, ())}
            on_path[r["id"]] = shown, answered
        for n, id in said.items():
            if taken[n] + back[n] != 1:
                bad("message %s was taken %d times and taken back %d times" % (id, taken[n], back[n]))
            if taken[n]:
                at = next(r["n"] for r in rows if r["type"] == "model-started" and n in r["body"]["takes"])
                end = next((r for r in rows if r["n"] > at and r["type"] in ("turn-ended", "moved", "forked")), None)
                if end is None:
                    bad("message %s is in a turn that never ended" % id)
                elif not acked[id] and end["body"].get("reason") == "done":
                    bad("message %s was not answered" % id)
                counts["messages " + (end["body"].get("reason", "?") if end else "?")] += 1
            else:
                counts["messages taken back"] += 1
                if acked[id]:
                    bad("message %s was taken back and answered" % id)
        calls = {id: p for r in rows for id, p in calls_of(r).items()}
        results = collections.Counter(r["body"]["call"] for r in rows if r["type"] == "tool-result")
        started = {r["body"]["call"] for r in rows if r["type"] == "tool-started"}
        if set(results) != set(calls) or any(n != 1 for n in results.values()):
            bad("calls and results do not match")
        for r in rows:
            if r["type"] != "tool-result":
                continue
            b = r["body"]
            name, outcome, t = b["name"], b["outcome"], json.loads(calls[b["call"]]["arguments"]).get("token")
            if outcome == "running":
                counts["%s goes on" % name] += 1
                ends = [x["body"] for x in rows if x["type"] == "work-ended" and x["body"]["work"] == b["work"]]
                if len(ends) != (r["n"] > fork):
                    bad("%s ended %d times" % (b["work"], len(ends)))
                if not ends:  # that is for the session which this is a copy of to know
                    continue
                b = dict(b, outcome=ends[0]["outcome"], parts=ends[0]["parts"])
                outcome = b["outcome"]
            counts["%s %s" % (name, outcome)] += 1
            if name in ("bash", "eval"):
                ran, ended = lines["start " + t], lines["end " + t]
                if outcome == "done" and (ran, ended) != (1, 1):
                    bad("%s %s is done and ran %d/%d" % (name, t, ran, ended))
                if outcome == "done" and "result-of-" + t not in text_of(b["parts"]):
                    bad("%s lost its output" % t)
                if (outcome in ("denied", "not-run") or b["call"] not in started) and ran:
                    bad("%s %s is %s and ran" % (name, t, outcome))
            if name == "bash" and ran and "denied" in calls[b["call"]]["arguments"]:
                # The agent can have been another one when the model called, or when the call was judged.
                began = [x["n"] for x in rows if b["call"] in calls_of(x)] + [x["n"] for x in rows if x["type"] == "tool-started" and x["body"]["call"] == b["call"]]
                if all(agent_at(rows, n) == "careful" for n in began):
                    bad("%s ran, which its agent may not run" % t)
                counts["commands that some agents may not run"] += 1
            if name == "bash" and ran:
                # As each writes to a file, no yes for longer covers another, so each has one of its own. It may have been judged
                # at any moment between the reply and its start.
                command, asked = calls[b["call"]]["arguments"], {x["id"]: x["n"] for x in rows if x["type"] == "request" and x["body"].get("call") == b["call"]}
                yes = [x["n"] for x in rows if x["type"] == "answer" and x["body"]["request"] in asked and x["body"].get("value") == "allow"]
                began = [x["n"] for x in rows if x["type"] == "tool-started" and x["body"]["call"] == b["call"]]
                since = [x["n"] for x in rows if b["call"] in calls_of(x)]
                always = all(mode_at(rows, n) == "ask" for n in range(since[0], began[0] + 1))
                if ("#approve" in command or always) and not (yes and yes[0] < began[0]):
                    bad("%s ran without the yes that it needed" % t)
                counts["commands that needed a yes"] += "#approve" in command or always
            if name == "ledger" and ledger.get(t, 0) != (outcome == "done") and outcome != "cancelled":
                bad("ledger %s is %s, and there %d times" % (t, outcome, ledger.get(t, 0)))
            if name == "edit":
                now = shared[str(self.edits[t.split("x")[0]])]
                there = now == t
                if outcome == "failed" and now.split("x")[0] == t.split("x")[0] and not there:
                    counts["edit made already by a call before it"] += 1
                elif outcome not in ("done", "cancelled", "denied", "not-run") or (outcome == "done") > there or (there and outcome in ("denied", "not-run")):
                    bad("edit %s is %s: %s, and there: %s" % (t, outcome, text_of(b["parts"])[:200], there))
            if r["body"]["outcome"] == "unknown" and r["n"] > fork:
                after = next((x for x in rows[r["n"]:] if x["type"] in ("model-started", "continue", "turn-ended")), None)
                if after is None or after["type"] == "model-started":
                    bad("the unknown outcome of %s was passed over" % t)
        self.check_told(rows, tree, fork, bad)
        self.check_begun(rows, tree, fork, lines, bad)
        counts["requests"] += len(log)
        for r in rows:
            counts["records: " + r["type"]] += 1
            if r["type"] == "turn-ended" and r["body"]["reason"] == "failed":
                # The mock's faults, four in a row, or a conversation it calls too long; nothing else.
                if not re.search("too long|Overloaded|^no$|closed|reset|Recv failure|transfer closed|Empty reply|the summary was cut", r["body"].get("message", ""), re.I):
                    bad("a turn failed: " + r["body"].get("message", "")[:200])
                counts["failed: " + re.sub(r"\d+", "#", r["body"].get("message", ""))[:70]] += 1


def waiting_with(agent, sessions):
    """What the sessions and their children wait for, twice, as one that is slow looks like one that is stuck."""
    def sample(client, sessions):
        found, sessions = [], list(sessions)
        while sessions:
            s = sessions.pop()
            try:
                state = client.call("state", session=s)
            except (Refused, TimeoutError) as e:
                found.append((s, repr(e)))
                continue
            rows = agent.records(s)
            requests = [e for e in agent.vendor.entries() if e.get("session") == s]
            found.append((s, dict({k: state.get(k) for k in ("activity", "reason", "turn", "open", "calls", "work", "requests", "last-turn")}, records=len(rows),
                                  asked=len([r for r in rows if r["type"] == "model-started"]), answered=[(e["arrived"], e.get("verdict")) for e in requests[-3:]],
                                  last=[(r["n"], r["time"], r["type"], r["body"].get("work") or r["body"].get("call")) for r in rows[-12:]])))
            sessions += [c["session"] for c in state["children"]]
        return found
    client = agent.client()
    print("NOW", time.time())
    first = sample(client, sessions)
    time.sleep(10)
    second = sample(client, sessions)
    for when, found in (("first", first), ("later", second)):
        for s, state in found:
            print("STATE", when, s, state)
    os.kill(agent.vendor.process.pid, signal.SIGUSR1)  # tells on standard error what its threads do
    time.sleep(1)
    pid = agent.process.pid
    print("GDB", subprocess.run("sudo gdb -p %d -batch -ex 'thread apply all bt 9' 2>&1 | grep -E '^Thread|^#' | cut -c1-150" % pid, shell=True, capture_output=True, text=True).stdout)
    print("CONNECTIONS", subprocess.run("ss -tnp | grep -E 'pid=(%d|%d),'" % (pid, agent.vendor.process.pid), shell=True, capture_output=True, text=True).stdout)
    for t in sorted(os.listdir("/proc/%d/task" % pid)):
        try:
            print("THREAD", t, open("/proc/%d/task/%s/syscall" % (pid, t)).read().split()[:3], open("/proc/%d/task/%s/stat" % (pid, t)).read().split(")")[1].split()[0])
        except OSError as e:
            print("THREAD", t, e)


start, kills, trials, agent = time.time(), 0, 0, None
try:
    while kills < KILLS and not problems:
        if trials % 25 == 0:
            print("trial %d, %d kills, %.0f s" % (trials, kills, time.time() - start), flush=True)
            if agent:
                agent.remove()
            agent = Chai(faults=FAULTS, init=INIT)
        t = Trial(agent, trials)
        trials += 1
        try:
            for _ in range(random.choice([1, 2, 2, 3, 4])):
                if problems:  # as it is now tells more than what comes after
                    break
                point = die_at() if random.random() < 0.5 else None
                agent.serve(die_at=point)
                t.run(time.time() + random.uniform(0.05, 1.2), True)
                if agent.process.poll() is not None:
                    counts["ended at " + point.rsplit(":", 1)[0]] += 1
                t.kill()
                kills += 1
                if random.random() < 0.15:
                    t.rebooted()
                if random.random() < 0.2:
                    t.met_later()
            if problems:
                break
            agent.serve()
            end = time.time() + 60
            while not t.run(end, False) and time.time() < end:
                pass
            if not all(v.state and rests(v) for v in t.views.values()):
                problem("no rest: %s" % {s: (v.state and {k: v.state.get(k) for k in ("activity", "reason", "calls", "work", "children", "queue")}) for s, v in t.views.items() if not (v.state and rests(v))})
                waiting_with(agent, [s for s, v in t.views.items() if not (v.state and rests(v))])
            t.tools.kill()
            agent.kill()
            t.check()
        finally:
            t.tools.kill()
            t.tools.wait()
        if trials % 25 == 0:
            db = sqlite3.connect(agent.data + "/sessions.db")
            if db.execute("PRAGMA integrity_check").fetchone()[0] != "ok":
                problem("the database is damaged")
            db.close()
except BaseException:
    traceback.print_exc()
    problems.append("the test itself failed")
print("seed %d: %d trials, %d kills, %.0f s, %d problems" % (SEED, trials, kills, time.time() - start, len(problems)))
print("last record when killed:", dict(windows.most_common()))
print("counts:", dict(sorted(counts.items())))
if agent:
    agent.kill()
    noise = collections.Counter(re.sub(r"[0-9a-f]{6,}|\d+", "#", l)[:140] for l in agent.logged().splitlines())
    print("log:", noise.most_common(8))
    if problems:
        agent.end_commands()
        agent.vendor.stop()
        print("kept", agent.base)
    else:
        agent.remove()
sys.exit(1 if problems else 0)
