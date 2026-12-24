#!/usr/bin/env python3
"""A mock vendor of three formats on 127.0.0.1. It follows the script in the user's messages, checks each request by
the vendors' rules, and ties each reply's reasoning to everything sent before it, as Claude does. Prints its port."""
import faulthandler, re, hashlib, itertools, json, os, random, signal, socket, struct, sys, threading, time

faulthandler.register(signal.SIGUSR1)
LOG = open(sys.argv[1], "a", buffering=1)
FAULTS = float(os.environ.get("MOCK_FAULTS", "0"))
DELAY = float(os.environ.get("MOCK_DELAY", "0.002"))
PLAIN = "MOCK_PLAIN" in os.environ  # so that the cost of a long request is Chai's
SUMMARY = "Summary of the conversation so far:\n"
lock, answered, tokens = threading.Lock(), {}, {}


class Broken(Exception):
    pass


def rule(name, ok):
    if not ok:
        raise Broken(name)


def digest(*things):
    return hashlib.sha256(json.dumps(things, sort_keys=True).encode()).hexdigest()


def clean(v):
    if isinstance(v, dict):
        return {k: clean(x) for k, x in v.items() if k != "cache_control"}
    return [clean(x) for x in v] if isinstance(v, list) else v


# Each reader checks a body and gives neutral turns: ("user", text), ("assistant", text, reasoning?), ("result", text)
def read_messages(body, account, headers):
    turns, before, open_, ids, tools = [], None, [], set(), {t["name"] for t in body.get("tools", [])}
    ms = clean(body["messages"])
    rule("some-message", ms)
    for i, m in enumerate(ms):
        role, blocks = m["role"], m["content"]
        rule("not-empty", blocks)
        types = [b["type"] for b in blocks]
        rule("no-blank-text", all(b["type"] != "text" or b["text"].strip() for b in blocks))
        if open_:
            rule("calls-answered-at-once", role == "user" and
                 [b["tool_use_id"] for b in blocks if b["type"] == "tool_result"] == open_)
        if role == "assistant":
            rule("first-is-user", before)
            rule("no-two-replies", before != "assistant")
            rule("not-only-thinking", any(t in ("text", "tool_use") for t in types))
            open_ = [b["id"] for b in blocks if b["type"] == "tool_use"]
            for b in blocks:
                if b["type"] == "tool_use":
                    rule("id-form", len(b["id"]) <= 64 and all(c.isalnum() or c in "_-" for c in b["id"]))
                    rule("ids-distinct", b["id"] not in ids)
                    rule("input-is-object", isinstance(b["input"], dict))
                    ids.add(b["id"])
                if b["type"] == "thinking":
                    want = digest(account, body.get("system"), clean(body.get("tools")), ms[:i])
                    if b["signature"] != want:
                        raise Broken("thinking-bound-to-another-conversation")
            turns.append(("assistant", "".join(b.get("text", "") for b in blocks), "thinking" in types))
        elif role == "user":
            rule("results-only-for-calls", open_ or "tool_result" not in types)
            k = 0
            while k < len(types) and types[k] == "tool_result":
                k += 1
            rule("results-first", "tool_result" not in types[k:])
            open_ = []
            turns += [("result", b["content"]) if b["type"] == "tool_result" else ("user", b["text"]) for b in blocks]
        else:
            rule("system-role", role == "system")
            rule("system-after-user", before == "user")
            rule("system-before-reply-or-end", i + 1 == len(ms) or ms[i + 1]["role"] == "assistant")
            for b in blocks:
                if b["type"] == "tool_addition":
                    rule("inline-tools-header", "inline-tools" in headers.get("anthropic-beta", ""))
                    tools.add(b["tool"]["definition"]["name"])
                elif b["type"] == "tool_removal":
                    rule("removed-tool-is-known", b["tool"]["name"] in tools)
                else:
                    turns.append(("told", b["text"]))
        before = role
    rule("ends-with-user", before != "assistant")
    return turns, ms, (body.get("system"), clean(body.get("tools")))


def read_responses(body, account, headers):
    turns, open_, ids, items, last = [], [], set(), body["input"], None
    rule("not-stored", body.get("store") is False)
    for i, it in enumerate(items):
        t = it["type"]
        if t == "function_call":
            rule("ids-distinct", it["call_id"] not in ids)
            rule("arguments-are-json", isinstance(json.loads(it["arguments"]), dict))
            if "id" in it:
                rule("call-id-with-its-reasoning", any(x["type"] == "reasoning" and x["id"][3:] == it["id"][3:].split("-")[0] for x in items[:i]))
            ids.add(it["call_id"])
            open_.append(it["call_id"])
        elif t == "function_call_output":
            rule("results-in-order", open_ and open_.pop(0) == it["call_id"])
            turns.append(("result", it["output"]))
        elif t == "reasoning":
            rule("reasoning-followed", i + 1 < len(items) and items[i + 1]["type"] in ("message", "function_call") and items[i + 1].get("role") in (None, "assistant"))
            if it["encrypted_content"] != digest(account, clean(body.get("tools")), items[:i]):
                raise Broken("reasoning-bound-to-another-conversation")
            last = True
        elif t == "additional_tools":
            rule("additional-tools", it["role"] == "developer" and it["tools"] and not open_)
        elif t == "message":
            rule("calls-answered-first", not open_ or it["role"] == "assistant")
            text = it["content"] if isinstance(it["content"], str) else "".join(c["text"] for c in it["content"])
            turns.append(({"developer": "told"}.get(it["role"], it["role"]), text) + ((last,) if it["role"] == "assistant" else ()))
            if it["role"] == "assistant":
                last = None
        else:
            raise Broken("unknown item " + t)
    rule("all-answered", not open_)
    return turns, items, clean(body.get("tools"))


def read_chat(body, account, headers):
    turns, open_, ids = [], [], set()
    for m in body["messages"]:
        role = m["role"]
        if role == "tool":
            rule("results-in-order", open_ and open_.pop(0) == m["tool_call_id"])
            turns.append(("result", m["content"]))
            continue
        rule("calls-answered-at-once", not open_)
        if role == "assistant":
            calls = m.get("tool_calls") or []
            rule("says-something", calls or (m["content"] or "").strip())
            rule("reasoning-field", "reasoning_content" in m)
            for c in calls:
                rule("ids-distinct", c["id"] not in ids)
                ids.add(c["id"])
                rule("arguments-are-json", isinstance(json.loads(c["function"]["arguments"]), dict))
            open_ = [c["id"] for c in calls]
            turns.append(("assistant", m["content"] or "", bool(m["reasoning_content"])))
        else:
            turns.append(({"system": "told"}.get(role, role), m["content"]))
    rule("all-answered", not open_)
    return turns, body["messages"], body.get("tools")


def interpret(turns):
    """The script in progress, how many replies it has had, and the messages nobody has replied to."""
    script, replies, unacked, refuse, overflow, thought = None, 0, [], False, False, False
    first = turns[0][1] if turns and turns[0][0] == "user" else next((t[1] for t in turns if t[0] == "user"), "")
    for k, t in enumerate(turns):
        if t[0] == "assistant":
            replies, unacked, thought = replies + 1, [], thought or t[2]
        elif t[0] == "user":
            text = t[1]
            if text.startswith(SUMMARY):
                s = json.loads(text[len(SUMMARY):])
                script, replies, unacked = s["script"], s["replies"], s["unacked"]
                continue
            try:
                m = json.loads(text.split("\n\nThe task:\n")[-1])  # after what an agent with its parent's conversation is told
            except ValueError:
                continue
            unacked = unacked + [m["id"]]
            refuse = refuse or (m.get("refuse") and thought)
            overflow = overflow or (m.get("overflow") and k > 0 and not first.startswith(SUMMARY))
            if "steps" in m:
                script, replies = m, 0
    return script, replies, unacked, refuse, overflow


def asked_by_work(turns):
    """The work that has asked something since the last reply."""
    since = turns[max([k for k, t in enumerate(turns) if t[0] == "assistant"] or [-1]) + 1:]
    return [m[1] for t in since if t[0] == "user" and (m := re.match(r"\[(\S+) asks you, and waits for your answer\]", t[1]))]


def as_new(call):
    """A model that is asked twice from one place makes a call twice, and each is a call of its own: what one does must not pass
    for what the other did."""
    token = call["args"].get("token")
    return json.loads(re.sub(r"%s(?!\d)" % token, "%sx%x" % (token, random.getrandbits(40)), json.dumps(call))) if token else call


def from_text(text):
    """The turns of a conversation given as text to summarise."""
    turns = []
    for who, said in re.findall(r"^\[(User|Program|Agent|Agent calls [^\]]*|Result of [^\]]*)\]: (.*?)(?=\n\n\[|\Z)", text, re.S | re.M):
        if who.startswith("Agent"):
            if not turns or turns[-1][0] != "assistant":
                turns.append(("assistant", "", False))
        else:
            turns.append(("user" if who == "User" else "told" if who == "Program" else "result", said.rstrip("\n")))
    return turns


def short(*things):
    return digest(*things)[:10]


def shown(turns):
    """What the model was sent, as short digests, with what the program told it after the rest of each user turn."""
    out, told = [], []
    for t in turns:
        kind, text = t[0], t[1]
        if text.startswith("<system-update>\n"):
            kind, text = "told", text[len("<system-update>\n"):-len("\n</system-update>")]
        if kind == "told":
            if not re.match(r"The tools? \S+ (is|are) no longer available|The tools below are added|These tools are no longer available", text) and (kind, text) != ("told", turns[0][1]):
                told.append([kind, short(text)])
        else:
            if kind == "assistant":
                out, told = out + told, []
            if text:
                out.append([kind, short(text)])
    return out + told


LEFT = "The user goes back to an earlier point"


def left_behind(text):
    """The summary of a branch: which messages were in what came to be summarised, and what else was asked."""
    order, rest = "", text.partition("\n\n")[2]
    if not rest.startswith("["):
        order, _, rest = rest.partition("\n\n")
    ids = re.findall(r'^\[User\]: \{"id": "([^"]+)"', rest, re.M)
    return "LEFT[%s] replies:%d results:%d order:%s earlier:%d" % (",".join(ids), rest.count("[Agent]:"), rest.count("[Result of"), order, rest.count("LEFT[")), order


def pieces(text, n=12):
    return [text[i:i + n] for i in range(0, len(text), n)] or [""]


class Reply:
    def __init__(self, format, account, body, seen, prefix, text, calls, delay, stop=None):
        self.stop = stop
        self.format, self.account, self.body, self.seen, self.prefix = format, account, body, seen, prefix
        self.text, self.calls, self.delay = text, calls, delay

    def events(self):
        return getattr(self, self.format)()

    def messages(self):
        ev = lambda t, **k: ("event: %s\ndata: %s\n\n" % (t, json.dumps(dict(k, type=t))))
        sig = digest(self.account, self.body.get("system"), clean(self.body.get("tools")), self.seen)
        yield ev("message_start", message={"usage": {"input_tokens": 10, "output_tokens": 1}})
        yield ev("content_block_start", index=0, content_block={"type": "thinking", "thinking": "", "signature": ""})
        yield ev("content_block_delta", index=0, delta={"type": "thinking_delta", "thinking": "hm"})
        yield ev("content_block_delta", index=0, delta={"type": "signature_delta", "signature": sig})
        yield ev("content_block_stop", index=0)
        yield ev("content_block_start", index=1, content_block={"type": "text", "text": ""})
        for p in pieces(self.text):
            yield ev("content_block_delta", index=1, delta={"type": "text_delta", "text": p})
        yield ev("content_block_stop", index=1)
        for i, c in enumerate(self.calls, 2):
            yield ev("content_block_start", index=i, content_block={"type": "tool_use", "id": "toolu_%016x" % random.getrandbits(64), "name": c["name"], "input": {}})
            for p in pieces(json.dumps(c["args"]), 60):
                yield ev("content_block_delta", index=i, delta={"type": "input_json_delta", "partial_json": p})
            yield ev("content_block_stop", index=i)
        yield ev("message_delta", delta={"stop_reason": self.stop or ("tool_use" if self.calls else "end_turn")}, usage={"output_tokens": 9})
        yield ev("message_stop")

    def responses(self):
        ev = lambda t, **k: "data: %s\n\n" % json.dumps(dict(k, type=t))
        key = "%012x" % random.getrandbits(48)
        out = [{"type": "reasoning", "id": "rs_" + key, "summary": [], "encrypted_content": digest(self.account, clean(self.body.get("tools")), self.seen)}]
        yield ev("response.output_item.added", output_index=0, item={"type": "reasoning", "id": out[0]["id"]})
        yield ev("response.output_item.done", output_index=0, item=out[0])
        out.append({"type": "message", "id": "msg_" + key, "role": "assistant", "content": [{"type": "output_text", "text": self.text}]})
        for p in pieces(self.text):
            yield ev("response.output_text.delta", output_index=1, delta=p)
        yield ev("response.output_item.done", output_index=1, item=out[1])
        for i, c in enumerate(self.calls, 2):
            item = {"type": "function_call", "id": "fc_%s-%d" % (key, i), "call_id": "call_%016x" % random.getrandbits(64), "name": c["name"], "arguments": json.dumps(c["args"])}
            yield ev("response.output_item.added", output_index=i, item=dict(item, arguments=""))
            yield ev("response.function_call_arguments.delta", output_index=i, delta=item["arguments"])
            yield ev("response.output_item.done", output_index=i, item=item)
        yield ev("response.completed", response={"usage": {"input_tokens": 10, "output_tokens": 9}})

    def chat(self):
        ev = lambda delta, reason=None: "data: %s\n\n" % json.dumps({"choices": [{"index": 0, "delta": delta, "finish_reason": reason}]})
        yield ev({"role": "assistant", "reasoning_content": "hm"})
        for p in pieces(self.text):
            yield ev({"content": p})
        for i, c in enumerate(self.calls):  # this vendor numbers each reply's calls from 0
            yield ev({"tool_calls": [{"index": i, "id": "call_%d" % i, "type": "function", "function": {"name": c["name"], "arguments": ""}}]})
            yield ev({"tool_calls": [{"index": i, "function": {"arguments": json.dumps(c["args"])}}]})
        yield ev({}, "tool_calls" if self.calls else "stop")
        yield "data: [DONE]\n\n"


def head(c, status, extra=""):
    c.sendall(("HTTP/1.1 %d X\r\ncontent-type: text/event-stream\r\ntransfer-encoding: chunked\r\n%s\r\n" % (status, extra)).encode())


def error(c, status, kind, message, extra=""):
    b = json.dumps({"type": "error", "error": {"type": kind, "message": message}}).encode()
    c.sendall(("HTTP/1.1 %d X\r\ncontent-type: application/json\r\ncontent-length: %d\r\n%s\r\n" % (status, len(b), extra)).encode() + b)
    return True


def serve(c):
    f = c.makefile("rb")
    try:
        while True:
            line = f.readline()
            if not line:
                return
            path, headers = line.split()[1].decode(), {}
            while (h := f.readline().strip()):
                k, v = h.decode().split(":", 1)
                headers[k.lower()] = v.strip()
            body = json.loads(f.read(int(headers.get("content-length", 0))) or b"{}")
            if not handle(c, path, headers, body):
                return
    except (BrokenPipeError, ConnectionResetError, ValueError):
        pass
    finally:
        try:
            c.close()
        except OSError:
            pass


arrivals = itertools.count(1)


def handle(c, path, headers, body):
    # A request is logged when its answer has ended, which can be after a later one's has.
    arrived = next(arrivals)

    def log(**k):
        with lock:
            LOG.write(json.dumps(dict(k, arrived=arrived)) + "\n")
    account = path.split("/")[1]
    if account == "token":  # a login server: each token lasts a moment
        with lock:
            tokens["renewals"] = tokens.get("renewals", 0) + 1
            t = tokens["now"] = "token-%d" % tokens["renewals"]
        time.sleep(0.05)
        log(token=t)
        b = json.dumps({"token": t, "lasts": body.get("lasts", 400)}).encode()
        c.sendall(b"HTTP/1.1 200 X\r\ncontent-type: application/json\r\ncontent-length: %d\r\n\r\n" % len(b) + b)
        return True
    format = {"messages": "messages", "responses": "responses", "completions": "chat"}[path.split("/")[-1]]
    session = headers.get("x-session", "?")
    key = headers.get("x-api-key") or headers.get("authorization", "")
    if account == "expiring":
        if key != tokens.get("now"):
            log(session=session, account=account, verdict="old token")
            return error(c, 401, "authentication_error", "the token has expired")
    if key == "wrong":
        return error(c, 401, "authentication_error", "invalid key")
    try:
        turns, seen, prefix = globals()["read_" + format](body, account, headers)
    except (Broken, KeyError, TypeError, ValueError) as e:
        log(session=session, account=account, verdict="invalid", rule=repr(e), body=body)
        stale = "bound" in str(e)
        return error(c, 400, "invalid_request_error",
                     "messages.1.content.0: Invalid `signature` in `thinking` block" if stale else "invalid: " + repr(e))
    # Asked at the end of a real conversation, real models go on with it instead.
    summary = turns[-1][0] == "user" and turns[-1][1].startswith("Summarise the conversation") and all(t[0] == "told" for t in turns[:-1])
    if summary:
        turns = from_text(turns[-1][1])
    left = turns[-1][0] == "user" and turns[-1][1].startswith(LEFT)
    order = ""
    if left:
        summary, (told, order) = True, left_behind(turns[-1][1])
    script, replies, unacked, refuse, overflow = interpret(turns if not left else [])
    entry = dict(left=left, **({} if PLAIN else dict(shown=shown(turns), items=[short(x) for x in seen], prefix=short(prefix))), session=session, account=account, model=body["model"], format=format, unacked=unacked, summary=summary, size=len(json.dumps(body)))
    if FAULTS and random.random() < FAULTS:
        fault = random.choice(["500", "429", "cut", "cut", "late-error", "reset"])
    else:
        fault = (script or {}).get("fault") if not summary and unacked else None
        if isinstance(fault, list):
            with lock:
                tokens[session, script["id"]] = n = tokens.get((session, script["id"]), 0) + 1
            fault = fault[n - 1] if n <= len(fault) else None
    if refuse and any(t[0] == "assistant" and t[2] for t in turns[:next(k for k, t in enumerate(turns) if t[0] == "user" and '"refuse"' in t[1])]):
        log(verdict="refused", **entry)
        return error(c, 400, "invalid_request_error", "messages.1.content.0: Invalid `signature` in `thinking` block")
    if order == "MOCK:fail":
        return error(c, 400, "invalid_request_error", "no")
    if (overflow and not summary) or fault == "always-too-long":
        log(verdict="too long", **entry)
        return error(c, 400, "invalid_request_error", "prompt is too long: 250000 tokens > 200000 maximum")
    if fault in ("500", "429"):
        log(verdict="fault " + fault, **entry)
        return error(c, int(fault), "api_error" if fault == "500" else "rate_limit_error", "no", "retry-after-ms: 20\r\n" if fault == "429" else "")
    if fault == "reset":
        log(verdict="fault reset", **entry)
        c.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
        c.close()
        return False
    calls, delay, stop = [], DELAY, None
    if left:
        text = {"MOCK:empty": " "}.get(order, told)
        stop = "max_tokens" if order == "MOCK:cut" else None
        delay = 0.03 if order == "MOCK:slow" else DELAY
        text += "word " * (40 if order == "MOCK:slow" else 0)
        if order == "MOCK:call":
            calls = [{"name": "bash", "args": {"command": "touch called"}}]
    elif summary:
        text = json.dumps({"script": script, "replies": replies, "unacked": [u for u in unacked]})
    else:
        text = "ack:%s; " % ",".join(unacked) + "reply %d to %s. " % (replies, script and script["id"])
        text += "word " * (script or {}).get("words", 10)
        steps = (script or {}).get("steps", [])
        delay = (script or {}).get("delay", DELAY)
        if replies < len(steps):
            calls = [as_new(c) for c in steps[replies]]
        if not (script or {}).get("mute"):
            calls = calls + [{"name": "work", "args": {"action": "message", "work": w, "text": json.dumps({"id": "w%x" % random.getrandbits(48)})}} for w in asked_by_work(turns)]
    with lock:
        k = (session, account)
        old = answered.get(k)
        entry["extends"] = None if summary else old is None or (old[1] == prefix and seen[:len(old[0])] == old[0])
    r = Reply(format, account, body, seen, prefix, text, calls, delay, stop)
    head(c, 200)
    events = list(r.events())
    cut = random.randrange(1, max(2, len(events) - 1)) if fault == "cut" else len(events) // 2 if fault == "late-error" else None
    for i, e in enumerate(events):
        if i == cut:
            log(verdict="fault " + fault, **entry)
            if fault == "cut":
                return False
            e = 'event: error\ndata: {"type":"error","error":{"type":"overloaded_error","message":"Overloaded"}}\n\n'
        b = e.encode()
        c.sendall(b"%x\r\n%s\r\n" % (len(b), b))
        if i == cut:
            c.sendall(b"0\r\n\r\n")
            return True
        if delay:
            time.sleep(delay)
    c.sendall(b"0\r\n\r\n")
    if not summary:
        with lock:
            answered[k] = (seen, prefix)
    log(verdict="answered", **entry)
    return True


s = socket.socket()
s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
s.bind(("127.0.0.1", int(sys.argv[2]) if len(sys.argv) > 2 else 0))
s.listen(256)
print(s.getsockname()[1], flush=True)


def accept():
    while True:
        c, _ = s.accept()
        c.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
        threading.Thread(target=serve, args=(c,), daemon=True).start()


threading.Thread(target=accept, daemon=True).start()
sys.stdin.read()  # ends with whoever started it
