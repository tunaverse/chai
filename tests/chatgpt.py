"""The sign-in to ChatGPT and requests on its plan, against a stand-in for OpenAI's login and API.
chatgpt.py [NAME ...]"""

import base64, hashlib, html, random, re, secrets, urllib.parse, urllib.request
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from cases import *

DIRECT = "chatgpt.tokens.use.direct"


def b64(data):
    return base64.urlsafe_b64encode(data).decode().rstrip("=")


def prime(bits):
    while True:
        n = random.getrandbits(bits) | (1 << (bits - 1)) | 1
        d, r = n - 1, 0
        while d % 2 == 0:
            d, r = d // 2, r + 1
        for _ in range(24):
            x = pow(random.randrange(2, n - 1), d, n)
            if x in (1, n - 1):
                continue
            for _ in range(r - 1):
                x = x * x % n
                if x == n - 1:
                    break
            else:
                break
        else:
            return n


def rsa_key():
    e = 65537
    while True:
        p, q = prime(1024), prime(1024)
        phi = (p - 1) * (q - 1)
        if p != q and phi % e:
            return p * q, e, pow(e, -1, phi)


KEY = rsa_key()


def signed(claims, key=KEY):
    n, _, d = key
    head = b64(json.dumps({"alg": "RS256", "kid": "one"}).encode()) + "." + b64(json.dumps(claims).encode())
    info = bytes.fromhex("3031300d060960864801650304020105000420") + hashlib.sha256(head.encode()).digest()
    block = b"\x00\x01" + b"\xff" * (256 - len(info) - 3) + b"\x00" + info
    return head + "." + b64(pow(int.from_bytes(block, "big"), d, n).to_bytes(256, "big"))


class OpenAI:
    """What OpenAI's login and Responses API do, as far as their documents say."""

    def __init__(self):
        self.lock = threading.Lock()
        self.codes, self.grants, self.clients = {}, {}, {}
        self.requests, self.refreshes, self.revoked, self.authorized, self.secrets = [], [], [], [], set()
        self.wrong = []
        self.revokes = True
        self.expires_in, self.scope = 3600, "openid profile email offline_access resource.invoke " + DIRECT
        self.ended, self.limited, self.barred, self.key, self.listed = set(), set(), set(), KEY, 0
        stand_in = self

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, *a):
                pass

            def do_GET(self):
                stand_in.got(self, None)

            def do_POST(self):
                stand_in.got(self, self.rfile.read(int(self.headers.get("Content-Length", 0))))

        self.server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        self.url = "http://127.0.0.1:%d" % self.server.server_address[1]
        threading.Thread(target=self.server.serve_forever, daemon=True).start()

    def check(self, ok, what):
        if not ok:
            self.wrong.append(what)

    def answer(self, h, status, body, kind="application/json", headers={}):
        data = body if isinstance(body, bytes) else json.dumps(body).encode()
        h.send_response(status)
        h.send_header("Content-Type", kind)
        h.send_header("Content-Length", str(len(data)))
        for k, v in headers.items():
            h.send_header(k, v)
        h.end_headers()
        h.wfile.write(data)

    def authorize(self, url, user="ann", **changed):
        """What the browser does at the address URL when USER allows: the address it is sent back to."""
        parts = urllib.parse.urlsplit(url)
        q = dict(urllib.parse.parse_qsl(parts.query))
        assert url.startswith(self.url + "/api/accounts/authorize?"), url
        self.authorized.append(q)
        client = q["client_id"] if q["client_id"] != "dynamic_agent_client" else "oaiapp_" + user
        code = secrets.token_hex(8)
        self.codes[code] = dict(q, client=client, user=user)
        back = dict({"code": code, "state": q["state"], "client_id": client}, **changed)
        return q["redirect_uri"] + "?" + urllib.parse.urlencode({k: v for k, v in back.items() if v is not None})

    def issue(self, grant):
        access, refresh = "access-" + secrets.token_hex(12), "refresh-" + secrets.token_hex(12)
        self.secrets |= {access, refresh}
        grant.update(access=access, refresh=refresh)
        return {"access_token": access, "refresh_token": refresh, "token_type": "Bearer",
                "expires_in": self.expires_in, "scope": self.scope}

    def got(self, h, body):
        path = urllib.parse.urlsplit(h.path).path
        with self.lock:
            self.check(h.headers.get("User-Agent") == "chai", "%s came from %s" % (path, h.headers.get("User-Agent")))
            self.check(not any("codex" in (k + v).lower() for k, v in h.headers.items()), "a header names Codex")
        if path == "/.well-known/jwks.json":
            n, e, _ = KEY
            key = {"kty": "RSA", "kid": "one", "n": b64(n.to_bytes(256, "big")), "e": b64(e.to_bytes(3, "big"))}
            return self.answer(h, 200, {"keys": [key]})
        if path.startswith("/api/accounts/oauth/"):
            form = dict(urllib.parse.parse_qsl(body.decode()))
            with self.lock:
                status, reply = self.token(form) if path.endswith("token") else self.revoke(form)
            return self.answer(h, status, reply)
        token = h.headers.get("Authorization", "")[len("Bearer "):]
        with self.lock:
            grant = next((g for g in self.grants.values() if g["access"] == token), None)
        if not grant:
            return self.answer(h, 401, {"detail": "not signed in"})
        if path == "/v1/models":
            self.listed += 1
            levels = [{"effort": e, "description": e} for e in ("low", "high", "ultra")]
            return self.answer(h, 200, {"models": [
                {"slug": "gpt-plan", "display_name": "Plan", "visibility": "list", "context_window": 123000,
                 "supported_reasoning_levels": levels, "input_modalities": ["text", "image"]},
                {"slug": "gpt-hidden", "display_name": "Hidden", "visibility": "hide"}]})
        self.respond(h, grant["user"], json.loads(body))

    def token(self, form):
        self.check(form.get("resource") == "https://api.openai.com/v1", "no resource: %s" % form.get("grant_type"))
        self.check("client_secret" not in form, "a secret was sent")
        if form["grant_type"] == "authorization_code":
            asked = self.codes.pop(form["code"], None)
            if not asked:
                return 400, {"error": "invalid_grant"}
            challenge = b64(hashlib.sha256(form["code_verifier"].encode()).digest())
            self.check(challenge == asked["code_challenge"], "the verifier is not that of the challenge")
            self.check(asked["code_challenge_method"] == "S256", "not S256")
            self.check(form["redirect_uri"] == asked["redirect_uri"], "another redirect_uri")
            self.check(form["client_id"] == asked["client"], "another client_id")
            user = asked["user"]
            grant = self.grants[user] = {"user": user, "client": asked["client"]}
            self.ended.discard(user)
            claims = {"iss": self.url, "aud": asked["client"], "sub": "sub-" + user, "email": user + "@example.com",
                      "nonce": asked["nonce"], "exp": int(time.time()) + 600}
            reply = dict(self.issue(grant), id_token=signed(claims, self.key))
            self.secrets.add(reply["id_token"])
            return 200, reply
        self.refreshes.append(form["client_id"])
        grant = next((g for g in self.grants.values() if g["refresh"] == form["refresh_token"]), None)
        if not grant or grant["user"] in self.ended:
            return 400, {"error": {"code": "refresh_token_reused", "message": form["refresh_token"]}}
        self.check(form["client_id"] == grant["client"], "renewed for another client")
        # Long enough for others to ask meanwhile.
        time.sleep(0.3)
        return 200, self.issue(grant)

    def revoke(self, form):
        self.revoked.append(form)
        if not self.revokes:
            return 503, {"error": "unavailable"}
        self.grants = {u: g for u, g in self.grants.items() if g["refresh"] != form["token"]}
        return 200, {}

    def respond(self, h, user, body):
        with self.lock:
            self.requests.append(dict(body, user=user, session=body.get("prompt_cache_key")))
            number = len(self.requests)
            self.check(body.get("store") is False and body.get("stream") is True, "not store false, stream true")
            refused = {"background", "conversation", "max_output_tokens", "metadata", "previous_response_id",
                       "temperature", "tools", "instructions"} & set(body)
            self.check(not refused, "sent %s" % refused)
            self.check(not any(i.get("role") == "system" for i in body["input"]), "a system message")
            self.check(body["input"][0].get("type") == "additional_tools", "the tools are not in the input")
            system = next(i for i in body["input"] if i.get("role") == "developer" and i.get("type") == "message")
            self.check("Chai" in system["content"] and "Codex" not in system["content"], "the prompt is not Chai's")
        if user in self.barred:
            error = {"code": "subscription_sharing_user_not_eligible", "message": "this user is not eligible"}
            return self.answer(h, 403, {"error": error})
        if user in self.limited:
            error = {"code": "subscription_sharing_usage_limit_exceeded", "message": "the limit is reached"}
            return self.answer(h, 429, {"error": error}, headers={"retry-after": "7200"})
        last = body["input"][-1]
        text = last["content"][0]["text"] if last.get("role") == "user" else None
        reasoning = {"type": "reasoning", "id": "rs_%d" % number, "summary": [],
                     "encrypted_content": "signed-by-%s-%d" % (user, number)}
        if text and text.startswith("run "):
            item = {"type": "function_call", "id": "fc_%d" % number, "call_id": "call_%d" % number, "name": "bash",
                    "arguments": json.dumps({"command": text[4:]})}
        else:
            said = "You said: %s" % text if text else "done"
            item = {"type": "message", "id": "msg_%d" % number, "role": "assistant", "status": "completed",
                    "content": [{"type": "output_text", "text": said}]}
        response = {"id": "resp_%d" % number, "model": body["model"], "status": "completed",
                    "usage": {"input_tokens": 100, "output_tokens": 10}}
        events = [{"type": "response.created", "response": response}]
        for i, one in enumerate([reasoning, item]):
            events.append({"type": "response.output_item.added", "output_index": i, "item": one})
            events.append({"type": "response.output_item.done", "output_index": i, "item": one})
        events.append({"type": "response.completed", "response": response})
        data = "".join("event: %s\ndata: %s\n\n" % (e["type"], json.dumps(e)) for e in events).encode()
        self.answer(h, 200, data, "text/event-stream")


def home(name, openai):
    c = Chai(name, '(options:set! models:model "chatgpt/gpt-plan")\n')
    c.env["CHAI_CHATGPT_STAND_IN"] = openai.url
    # No test starts a real browser: what would open it only notes what it was given.
    os.makedirs(c.home + "/bin")
    for opener in ("xdg-open", "open"):
        path = "%s/bin/%s" % (c.home, opener)
        write(path, '#!/bin/sh\nprintf %s "$*" > "$HOME/opened.new" && mv "$HOME/opened.new" "$HOME/opened"\n')
        os.chmod(path, 0o755)
    c.env["PATH"] = c.home + "/bin:" + c.env["PATH"]
    return c


def sent_on_pages(c):
    return [f for f in os.listdir(c.data + "/chatgpt") if f.startswith("sign-in.")]


class Command:
    """chai login, as it runs in a terminal."""

    def __init__(self, c, *arguments):
        self.p = subprocess.Popen(
            [BIN, *arguments], env=c.env, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True,
        )
        self.said = ""

    def until(self, pattern):
        watchdog = threading.Timer(60, self.p.kill)
        watchdog.start()
        try:
            while not (found := re.search(pattern, self.said)):
                line = self.p.stdout.readline()
                assert line, "it ended, having said: %s" % self.said
                self.said += line
            return found[0]
        finally:
            watchdog.cancel()

    def address(self):
        return self.until(r"http://\S+/authorize\?\S+(?=\n)")

    def paste(self, line):
        self.p.stdin.write(line + "\n")
        self.p.stdin.flush()

    def end(self):
        out, _ = self.p.communicate(timeout=60)
        self.said += out
        return self.p.returncode


def browse(address):
    try:
        with urllib.request.urlopen(address, timeout=20) as r:
            return r.status
    except urllib.error.HTTPError as e:
        return e.code


def login(c, openai, *name, user="ann"):
    command = Command(c, "login", "chatgpt", *name)
    assert browse(openai.authorize(command.address(), user)) == 200
    assert command.end() == 0, command.said
    return command


def account(c, name="default"):
    with open("%s/chatgpt/%s.json" % (c.data, name)) as f:
        return json.load(f)


def mode(path):
    return os.stat(path).st_mode & 0o777


def told(c, k, session, text):
    """Sends TEXT, and gives the records of the turn's end."""
    before = len(c.records(session)) if session in c.sessions() else 0
    if not before:
        k.ask("create", session=session, about={"folder": c.home + "/work"})
    k.ask("send", session=session, id=secrets.token_hex(4), text=text)
    end = time.time() + 30
    while not any(r["type"] == "turn-ended" for r in c.records(session)[before:]):
        assert time.time() < end, "no end of the turn: %s" % c.records(session)[before:]
        time.sleep(0.02)
    return c.records(session)[before:]


def reply_of(records):
    return [r["body"] for r in records if r["type"] == "reply"][-1]


def failure_of(records):
    return [r["body"] for r in records if r["type"] == "failed"][-1]


def no_secret_told(c, openai, *said):
    """No token is anywhere but in the files of the accounts."""
    places = list(said)
    for folder, folders, files in os.walk(c.home):
        for f in files:
            path = os.path.join(folder, f)
            if "/chatgpt/" not in path and os.path.isfile(path) and os.path.getsize(path) < 20_000_000:
                with open(path, "rb") as opened:
                    places.append(opened.read().decode("latin-1"))
    assert openai.secrets and not [s for s in openai.secrets for p in places if s in p], "a token was told"


def signed_in_by_the_browser():
    openai = OpenAI()
    c = home("browser", openai)
    c.env["DISPLAY"] = ":0"
    command = Command(c, "login", "chatgpt")
    address = command.address()
    # What opens the browser is not given the address, which other users could read, but a page of this user's only.
    end = time.time() + 20
    while not os.path.exists(c.home + "/opened"):
        assert time.time() < end, "nothing was opened"
        time.sleep(0.02)
    with open(c.home + "/opened") as opened:
        page = opened.read()
    assert page.startswith(c.data + "/chatgpt/sign-in.") and mode(page) == 0o600, page
    with open(page) as written:
        assert html.unescape(re.search('url=([^"]*)"', written.read())[1]) == address
    good = openai.authorize(address)
    q = openai.authorized[-1]
    assert q["client_id"] == "dynamic_agent_client" and q["agent_name_hint"] == "Chai", q
    assert q["ext_agent_host_id"].startswith("urn:uuid:") and "id_token_hint" not in q, q
    assert q["redirect_uri"].startswith("http://127.0.0.1:") and q["redirect_uri"].endswith("/auth/callback"), q
    assert q["resource"] == "https://api.openai.com/v1" and DIRECT in q["scope"].split(), q
    # Another's answer, and another page, do not end the sign-in.
    assert browse(openai.authorize(address, "eve", state="another")) == 400
    assert browse(q["redirect_uri"].replace("callback", "other")) == 404
    assert browse(q["redirect_uri"] + "?x=%-1&y=%+f") == 400
    assert browse(good) == 200
    assert command.end() == 0, command.said
    assert not sent_on_pages(c)
    assert "ann@example.com" in command.said and "chatgpt/gpt-plan" in command.said, command.said
    assert "gpt-hidden" not in command.said
    saved = account(c)
    assert saved["client_id"] == "oaiapp_ann" and saved["subject"] == "sub-ann" and saved["id_token"] in openai.secrets
    assert mode(c.data + "/chatgpt/default.json") == 0o600 and mode(c.data + "/chatgpt") == 0o700

    c.start()
    k = c.connect()
    records = told(c, k, "a", "run env")
    reply = reply_of(records)
    assert reply["vendor"] == "chatgpt" and reply["account"] == "default:sub-ann" and text_of(reply) == "done", reply
    assert "cost" not in reply and "price" not in reply, reply
    ran = [r["body"] for r in records if r["type"] == "ended"][0]
    assert ran["outcome"] == "done" and not [s for s in openai.secrets if s in ran["text"]], ran
    # What OpenAI signed comes back to it with the next request.
    sealed = [i.get("encrypted_content") for i in openai.requests[-1]["input"]]
    assert "signed-by-ann-1" in sealed, openai.requests[-1]
    models = {m["model"]: m for m in k.ask("models")["models"]}
    plan = models["chatgpt/gpt-plan"]
    assert plan["window"] == 123000 and plan["efforts"] == ["low", "high"] and plan["images"] is True, plan
    assert "chatgpt/gpt-hidden" not in models
    k.ask("set", session="a", id="effort", effort="high")
    told(c, k, "a", "hard")
    assert openai.requests[-1]["reasoning"]["effort"] == "high", openai.requests[-1]
    # The list of models is asked for anew when it is a day old.
    listed, asked = c.data + "/chatgpt/default.models.json", openai.listed
    os.utime(listed, (time.time() - 90000,) * 2)
    told(c, k, "a", "later")
    end = time.time() + 20
    while not (openai.listed > asked and os.stat(listed).st_mtime > time.time() - 60):
        assert time.time() < end, "the models were not asked for again"
        time.sleep(0.02)
    no_secret_told(c, openai, command.said)
    assert not openai.wrong, openai.wrong
    c.kill()


def signed_in_by_a_pasted_address():
    openai = OpenAI()
    c = home("pasted", openai)
    command = Command(c, "login", "chatgpt", "work")
    address = command.address()
    good = openai.authorize(address, "bob")
    command.paste("")
    command.paste("not an address")
    command.until("starts with http")
    command.paste(good.replace("state=", "state=x"))
    command.until("of another sign-in")
    command.paste("  " + good + "  ")
    assert command.end() == 0, command.said
    # macOS has a desktop whatever the environment says, so there what opens the browser is run here too.
    assert sys.platform == "darwin" or not os.path.exists(c.home + "/opened")
    assert account(c, "work")["subject"] == "sub-bob" and "chatgpt/gpt-plan@work" in command.said, command.said

    # A second time, the registration is the one of the first, and no other account takes the name.
    login(c, openai, "work", user="bob")
    q = openai.authorized[-1]
    assert q["client_id"] == "oaiapp_bob" and "agent_name_hint" not in q and q["login_hint"] == "bob@example.com", q
    assert q["ext_agent_host_id"] == openai.authorized[0]["ext_agent_host_id"]
    command = Command(c, "login", "chatgpt", "work")
    assert browse(openai.authorize(command.address(), "eve")) == 200
    assert command.end() != 0 and "another ChatGPT account" in command.said, command.said
    assert account(c, "work")["subject"] == "sub-bob"

    # Connections that send nothing, or a byte at a time, hold nobody up.
    command = Command(c, "login", "chatgpt", "work")
    good = openai.authorize(command.address(), "bob")
    port = urllib.parse.urlsplit(openai.authorized[-1]["redirect_uri"]).port
    silent = [socket.create_connection(("127.0.0.1", port)) for _ in range(8)]
    done = threading.Event()

    def trickle():
        try:
            while not done.wait(0.2):
                silent[0].sendall(b"G")
        except OSError:
            pass

    sender = threading.Thread(target=trickle)
    sender.start()
    try:
        time.sleep(0.5)
        began = time.time()
        assert browse(good) == 200 and time.time() - began < 3, time.time() - began
        assert command.end() == 0, command.said
    finally:
        done.set()
        sender.join()
        for s in silent:
            s.close()
    assert not openai.wrong, openai.wrong


def a_sign_in_that_is_given_up():
    openai = OpenAI()
    c = home("givenup", openai)
    c.env["DISPLAY"] = ":0"
    for how in (signal.SIGINT, signal.SIGTERM):
        command = Command(c, "login", "chatgpt")
        address = command.address()
        time.sleep(0.5)
        assert command.p.poll() is None, command.p.communicate()
        command.p.send_signal(how)
        command.p.wait(10)
        try:
            browse(openai.authorize(address))
            raise AssertionError("something still listens")
        except urllib.error.URLError:
            pass
        assert not sent_on_pages(c), sent_on_pages(c)
    assert not os.path.exists(c.data + "/chatgpt/default.json")


def not_signed_in():
    openai = OpenAI()
    c = home("refused", openai)

    def fails(why, **changed):
        command = Command(c, "login", "chatgpt")
        browse(openai.authorize(command.address(), **changed))
        assert command.end() != 0 and why in command.said, command.said
        assert not os.path.exists(c.data + "/chatgpt/default.json")

    fails("access_denied", code=None, client_id=None, error="access_denied")
    fails("did not register", client_id=None)
    openai.scope = "openid profile email offline_access"
    fails("did not allow Chai to use your ChatGPT plan")
    openai.scope += " " + DIRECT
    openai.key = rsa_key()
    fails("signature is wrong")
    for wrong in (["login", "chatgpt", "../x"], ["login", "chatgpt", "a", "b"], ["login", "nothing"]):
        r = c.command(*wrong)
        assert r.returncode != 0 and r.stderr, (wrong, r)
    r = c.command("logout", "chatgpt")
    assert r.returncode == 0 and "not signed in" in r.stdout, r
    c.start()
    k = c.connect()
    failure = failure_of(told(c, k, "a", "hello"))
    assert "chai login chatgpt default" in failure["why"], failure
    assert failure["sign-in"] == {"vendor": "chatgpt", "account": "default"}, failure
    assert not openai.requests
    c.kill()


def renewed_and_ended():
    openai = OpenAI()
    c = home("renewed", openai)
    openai.expires_in = 100
    login(c, openai)
    openai.expires_in = 3600
    c.start()
    k = c.connect()
    # Due at once for four sessions, and renewed once.
    for s in "abcd":
        k.ask("create", session=s, about={"folder": c.home + "/work"})
    for s in "abcd":
        k.ask("send", session=s, id="m" + s, text="hello")
    end = time.time() + 30
    while not all(any(r["type"] == "turn-ended" for r in c.records(s)) for s in "abcd"):
        assert time.time() < end, "no end"
        time.sleep(0.02)
    assert all(text_of(reply_of(c.records(s))) == "You said: hello" for s in "abcd")
    assert openai.refreshes == ["oaiapp_ann"], openai.refreshes

    # One that is refused before its time is renewed, and the request sent again.
    openai.grants["ann"]["access"] = "refused-now"
    assert text_of(reply_of(told(c, k, "a", "again"))) == "You said: again"
    assert len(openai.refreshes) == 2 and account(c)["access_token"] == openai.grants["ann"]["access"]

    openai.ended.add("ann")
    openai.grants["ann"]["access"] = "refused-now"
    failure = failure_of(told(c, k, "a", "more"))
    assert "has ended" in failure["why"] and "chai login chatgpt default" in failure["why"], failure
    assert failure["sign-in"] == {"vendor": "chatgpt", "account": "default"}, failure
    saved = account(c)
    assert "refresh_token" not in saved and "access_token" not in saved and saved["client_id"] == "oaiapp_ann", saved
    assert "id_token" in saved, saved
    refreshes = len(openai.refreshes)
    assert "chai login chatgpt default" in failure_of(told(c, k, "a", "still"))["why"]
    assert len(openai.refreshes) == refreshes

    # One that ended by itself is hinted at the next sign-in, by a client's.
    n = begun(k, "sign-in", vendor="chatgpt")
    assert hint_of(heard(k, n, "address")["address"]) == saved["id_token"]
    k.ask("sign-in-answer", **{"sign-in": n}, cancel=True)
    heard(k, n, "failed")
    login(c, openai)
    assert openai.authorized[-1]["client_id"] == "oaiapp_ann"
    assert text_of(reply_of(told(c, k, "a", "back"))) == "You said: back"

    # Signing out ends it for the Chai that runs.
    r = c.command("logout", "chatgpt", check=True)
    assert "Signed out" in r.stdout and openai.revoked[-1]["token_type_hint"] == "refresh_token", (r, openai.revoked)
    assert openai.revoked[-1]["client_id"] == "oaiapp_ann" and "refresh_token" not in account(c)
    assert "id_token" not in account(c)
    assert "chai login chatgpt default" in failure_of(told(c, k, "a", "gone"))["why"]
    no_secret_told(c, openai)
    assert not openai.wrong, openai.wrong
    c.kill()


def two_accounts_and_a_limit():
    openai = OpenAI()
    c = home("accounts", openai)
    login(c, openai, user="ann")
    login(c, openai, "work", user="bob")
    c.start()
    k = c.connect()
    assert reply_of(told(c, k, "a", "one"))["account"] == "default:sub-ann"
    assert k.ask("state", session="a")["model"] == "chatgpt/gpt-plan@default"
    openai.limited.add("ann")
    sent = len(openai.requests)
    failure = failure_of(told(c, k, "a", "two"))
    assert failure["kind"] == "quota" and "the ChatGPT account default is at a usage limit" in failure["why"], failure
    assert "it can be asked again at" in failure["why"] and failure["retry-at"] > time.time() * 1000 + 7_000_000
    # Nothing changes the account by itself, nor asks again.
    assert [r["user"] for r in openai.requests[sent:]] == ["ann"], openai.requests[sent:]

    k.ask("set", session="a", id="to-work", model="chatgpt/gpt-plan@work")
    reply = reply_of(told(c, k, "a", "three"))
    assert reply["account"] == "work:sub-bob" and openai.requests[-1]["user"] == "bob", reply
    assert openai.requests[-1]["model"] == "gpt-plan"
    # What one account signed is not given to another, and is to its own.
    assert not [i for i in openai.requests[-1]["input"] if i.get("encrypted_content")], openai.requests[-1]
    told(c, k, "a", "four")
    sealed = [i["encrypted_content"] for i in openai.requests[-1]["input"] if i.get("encrypted_content")]
    assert len(sealed) == 1 and sealed[0].startswith("signed-by-bob"), sealed
    assert k.ask("state", session="a")["model"] == "chatgpt/gpt-plan@work"
    # Another session has the default's still.
    openai.limited.clear()
    assert reply_of(told(c, k, "b", "five"))["account"] == "default:sub-ann"
    # A user who may not use his plan so is told, and nothing is sent again.
    openai.barred.add("ann")
    sent, refreshes = len(openai.requests), len(openai.refreshes)
    failure = failure_of(told(c, k, "b", "barred"))
    assert "not eligible" in failure["why"], failure
    assert len(openai.requests) == sent + 1 and len(openai.refreshes) == refreshes, openai.requests[sent:]
    openai.barred.clear()
    try:
        k.ask("set", session="a", id="nobody", model="chatgpt/gpt-plan@nobody")
        raise AssertionError("an account that is not signed in was chosen")
    except RuntimeError as e:
        assert "chai login chatgpt nobody" in str(e), e
    assert not openai.wrong, openai.wrong
    c.kill()

    # A default that is signed out stays the default: the session does not move to the other account.
    c.command("logout", "chatgpt", check=True)
    c.start()
    k = c.connect()
    sent = len(openai.requests)
    assert "chai login chatgpt default" in failure_of(told(c, k, "b", "signed out"))["why"]
    assert len(openai.requests) == sent
    c.kill()

    # The default of init.ss.
    c.configure('(options:set! models:model "chatgpt/gpt-plan")\n(import (chatgpt))\n'
                '(options:set! chatgpt:account "work")\n')
    c.start()
    k = c.connect()
    assert reply_of(told(c, k, "c", "six"))["account"] == "work:sub-bob"
    c.kill()


def a_session_keeps_its_account():
    openai = OpenAI()
    c = home("kept", openai)
    login(c, openai, "work", user="bob")
    c.start()
    k = c.connect()
    assert reply_of(told(c, k, "a", "one"))["account"] == "work:sub-bob"
    assert k.ask("state", session="a")["model"] == "chatgpt/gpt-plan@work"
    k.ask("create", session="chosen", about={"folder": c.home + "/work"})
    k.ask("set", session="chosen", id="unnamed", model="chatgpt/gpt-plan")
    assert k.ask("state", session="chosen")["model"] == "chatgpt/gpt-plan@work"

    # The option's account signed in later takes no session over.
    login(c, openai, user="ann")
    for session in ("a", "chosen"):
        assert reply_of(told(c, k, session, "two"))["account"] == "work:sub-bob"
        assert openai.requests[-1]["user"] == "bob"

    # Another person under a session's account name is not given it, nor a copy of it, until the user chooses so.
    c.command("logout", "chatgpt", "work", check=True)
    os.remove(c.data + "/chatgpt/work.json")
    login(c, openai, "work", user="eve")
    k.ask("fork", session="a", at=next(r["n"] for r in c.records("a") if r["type"] == "message"), new="copy")
    sent = len(openai.requests)
    for session in ("a", "copy"):
        failure = failure_of(told(c, k, session, "three"))
        assert "another ChatGPT account than this session was with" in failure["why"], failure
    assert len(openai.requests) == sent, openai.requests[sent:]
    k.ask("set", session="a", id="again", model="chatgpt/gpt-plan@work")
    assert reply_of(told(c, k, "a", "four"))["account"] == "work:sub-eve"
    sealed = [i.get("encrypted_content", "") for i in openai.requests[-1]["input"]]
    assert openai.requests[-1]["user"] == "eve" and not [s for s in sealed if "bob" in s], sealed
    c.kill()

    # A token is sent only to where it is from.
    other = OpenAI()
    c.env["CHAI_CHATGPT_STAND_IN"] = other.url
    c.start()
    k = c.connect()
    assert "chai login chatgpt default" in failure_of(told(c, k, "new", "five"))["why"]
    assert not other.requests and not other.refreshes and not openai.wrong, (other.requests, openai.wrong)
    c.kill()


def begun(k, do, **fields):
    """The number of the request DO, whose news come in messages."""
    assert set(k.ask(do, **fields)) == {"answer"}
    return k.number


def heard(k, number, field, of="sign-in"):
    def found():
        return [m for m in k.signing if m.get(of) == number and field in m]

    k.until(lambda: found(), 30)
    return found()[0]


def listens(redirect):
    try:
        socket.create_connection(("127.0.0.1", urllib.parse.urlsplit(redirect).port), 1).close()
        return True
    except OSError:
        return False


def no_longer_listens(redirect):
    end = time.time() + 20
    while listens(redirect):
        assert time.time() < end, "something still listens"
        time.sleep(0.02)


def code_of(openai, back):
    """The code of the address BACK, which nothing is to keep."""
    code = dict(urllib.parse.parse_qsl(urllib.parse.urlsplit(back).query))["code"]
    openai.secrets.add(code)
    return code


def without_addresses(openai, messages):
    """MESSAGES but for the address of each, in which nothing is to be but the ID token that hints at the account."""
    for m in messages:
        assert not [s for s in openai.secrets if s in m.get("address", "") and not s.startswith("eyJ")], "a token was told"
    return [{k: v for k, v in m.items() if k != "address"} for m in messages]


def hint_of(address):
    return dict(urllib.parse.parse_qsl(urllib.parse.urlsplit(address).query)).get("id_token_hint")


def chatgpt_of(k):
    (vendor,) = [v for v in k.ask("accounts")["vendors"] if v["vendor"] == "chatgpt"]
    assert vendor["label"] == "ChatGPT" and vendor["usage"].startswith("https://chatgpt.com/"), vendor
    return {a["name"]: a for a in vendor["accounts"]}


def signed_in_by_a_client():
    openai = OpenAI()
    c = home("client", openai)
    c.env["DISPLAY"] = ":0"
    c.start()
    k, other = c.connect(), c.connect()
    assert chatgpt_of(k) == {}
    assert failure_of(told(c, k, "a", "hello"))["sign-in"] == {"vendor": "chatgpt", "account": "default"}

    # With the browser on this computer nothing is pasted, and Chai opens nothing itself.
    n = begun(k, "sign-in", vendor="chatgpt")
    page = heard(k, n, "address")
    assert page["paste"] == "Address" and "another computer" in page["note"], page
    back = openai.authorize(page["address"])
    code_of(openai, back)
    assert browse(back) == 200
    assert heard(k, n, "done")["as"] == "ann@example.com"
    assert chatgpt_of(k) == {"default": {"name": "default", "signed-in": True, "as": "ann@example.com"}}
    assert text_of(reply_of(told(c, k, "a", "now"))) == "You said: now"

    # From another computer the address is pasted; a wrong one is said, and the sign-in goes on.
    n = begun(k, "sign-in", vendor="chatgpt", account="work")
    back = openai.authorize(heard(k, n, "address")["address"], "bob")
    code_of(openai, back)
    k.ask("sign-in-answer", **{"sign-in": n}, text="something else")
    assert "starts with http" in heard(k, n, "wrong")["wrong"]
    k.ask("sign-in-answer", **{"sign-in": n}, text=back.replace("state=", "state=x"))
    k.until(lambda: any("another sign-in" in m.get("wrong", "") for m in k.signing), 30)
    k.ask("sign-in-answer", **{"sign-in": n}, text=back)
    assert heard(k, n, "done")["as"] == "bob@example.com"
    assert {a["as"] for a in chatgpt_of(k).values()} == {"ann@example.com", "bob@example.com"}

    # What the vendor refuses ends it, and what was pasted is not repeated.
    n = begun(k, "sign-in", vendor="chatgpt", account="third")
    back = openai.authorize(heard(k, n, "address")["address"], "eve")
    code = code_of(openai, back)
    openai.codes.clear()
    k.ask("sign-in-answer", **{"sign-in": n}, text=back)
    why = heard(k, n, "failed")["failed"]
    assert code not in why and "third" not in chatgpt_of(k), why
    for wrong in ({"vendor": "nobody"}, {"vendor": "chatgpt", "account": "../x"}):
        try:
            n = begun(k, "sign-in", **wrong)
        except RuntimeError as e:
            assert "no plugin signs in" in str(e), e
        else:
            assert "cannot name an account" in heard(k, n, "failed")["failed"]

    assert not other.signing and not os.path.exists(c.home + "/opened")
    no_secret_told(c, openai, json.dumps([without_addresses(openai, k.signing), k.records, k.notices]))
    assert not openai.wrong, openai.wrong
    c.kill()


def a_clients_sign_in_ends_and_signs_out():
    openai = OpenAI()
    c = home("ends", openai)
    login(c, openai)
    saved = account(c)
    c.start()
    k, other = c.connect(), c.connect()

    def sign_in(client):
        n = begun(client, "sign-in", vendor="chatgpt")
        address = heard(client, n, "address")["address"]
        q = dict(urllib.parse.parse_qsl(urllib.parse.urlsplit(address).query))
        assert q["id_token_hint"] == account(c)["id_token"] and q["client_id"] == "oaiapp_ann", q
        assert listens(q["redirect_uri"])
        return n, q["redirect_uri"]

    n, redirect = sign_in(k)
    k.ask("sign-in-answer", **{"sign-in": n}, cancel=True)
    assert heard(k, n, "failed")["failed"] == "cancelled"
    no_longer_listens(redirect)
    try:
        k.ask("sign-in-answer", **{"sign-in": n}, text="late")
        raise AssertionError("an answer to a sign-in that is over was taken")
    except RuntimeError as e:
        assert "over" in str(e), e

    gone = c.connect()
    n, redirect = sign_in(gone)
    gone.close()
    no_longer_listens(redirect)

    # A second sign-in to the account takes the first one's place.
    first, redirect = sign_in(k)
    second, another = sign_in(other)
    assert "another sign-in" in heard(k, first, "failed")["failed"]
    no_longer_listens(redirect)
    assert listens(another)
    assert account(c) == saved

    # Signing out ends it too, and what the vendor did not confirm is said.
    openai.revokes = False
    n = begun(k, "sign-out", vendor="chatgpt", account="default")
    assert "ChatGPT's settings" in heard(k, n, "done", "sign-out")["unconfirmed"]
    assert "signed out" in heard(other, second, "failed")["failed"]
    no_longer_listens(another)
    assert chatgpt_of(k)["default"]["signed-in"] is False
    assert not {"access_token", "refresh_token", "id_token"} & set(account(c))

    openai.revokes = True
    n = begun(k, "sign-in", vendor="chatgpt")
    address = heard(k, n, "address")["address"]
    assert hint_of(address) is None, "hinted after a sign-out"
    back = openai.authorize(address)
    code_of(openai, back)
    assert browse(back) == 200
    heard(k, n, "done")
    saved = account(c)
    n = begun(k, "sign-out", vendor="chatgpt", account="default")
    assert "unconfirmed" not in heard(k, n, "done", "sign-out")
    assert openai.revoked[-1]["token"] == saved["refresh_token"]

    login(c, openai)
    saved = account(c)
    n, redirect = sign_in(k)
    try:
        k.ask("restart", now=True)
    except Gone:
        pass
    no_longer_listens(redirect)
    assert account(c) == saved
    told_to = without_addresses(openai, k.signing + other.signing)
    no_secret_told(c, openai, json.dumps([told_to, k.records, k.notices]))
    assert not openai.wrong, openai.wrong
    c.kill()


if __name__ == "__main__":
    run([signed_in_by_the_browser, signed_in_by_a_pasted_address, a_sign_in_that_is_given_up, not_signed_in,
         renewed_and_ended, two_accounts_and_a_limit, a_session_keeps_its_account, signed_in_by_a_client,
         a_clients_sign_in_ends_and_signs_out])
