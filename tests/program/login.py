#!/usr/bin/env python3
"""A vendor with a login server on 127.0.0.1, which follows RFC 6749, 7636 and 8628 where they say what to refuse. Prints its
port. /authorize stands for the page where the user agrees, at once, and /approve and /deny for the one where he types a code.
/next has the next requests for a token end as it says: with a status, with an error, or with no answer (hang). With /keep the
server gives a refresh token only at the sign-in, which stays good, and does not say how long a token lasts."""
import base64, hashlib, json, os, re, secrets, sys, threading, time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import parse_qs, urlencode, urlsplit

LASTS = float(os.environ.get("LOGIN_LASTS", "3600"))
lock, log = threading.Lock(), []
codes, devices, refresh, spent, access, following = {}, {}, set(), set(), {}, []
keeps = False


class Refused(Exception):
    pass


def rule(error, ok):
    if not ok:
        raise Refused(error)


def new_tokens(renewed=False):
    a, r = "access-" + secrets.token_hex(8), "refresh-" + secrets.token_hex(8)
    access[a] = time.time() + LASTS
    if keeps and renewed:
        return {"access_token": a, "token_type": "Bearer"}
    refresh.add(r)
    return {"access_token": a, "refresh_token": r, "token_type": "Bearer", "expires_in": LASTS}


def token(f):
    kind = f.get("grant_type")
    if kind == "authorization_code":
        challenge, page = codes.pop(f.get("code"), (None, None))
        rule("invalid_grant", challenge and page == f.get("redirect_uri"))
        proof = base64.urlsafe_b64encode(hashlib.sha256(f.get("code_verifier", "").encode()).digest()).decode().rstrip("=")
        rule("invalid_grant", 43 <= len(f["code_verifier"]) <= 128 and proof == challenge)
        return new_tokens()
    if kind == "refresh_token":
        given = f.get("refresh_token")
        if given in spent:  # somebody has a copy, so nobody keeps the login
            refresh.clear()
            access.clear()
        rule("invalid_grant", given in refresh)
        if not keeps:
            refresh.remove(given)
            spent.add(given)
        return new_tokens(renewed=True)
    if kind == "urn:ietf:params:oauth:grant-type:device_code":
        rule("expired_token", f.get("device_code") in devices)
        rule("access_denied", devices[f["device_code"]]["approved"] is not False)
        rule("authorization_pending", devices[f["device_code"]]["approved"])
        del devices[f["device_code"]]
        return new_tokens()
    raise Refused("unsupported_grant_type")


def authorize(f):
    page = urlsplit(f["redirect_uri"])
    assert f["response_type"] == "code" and f["code_challenge_method"] == "S256" and page.hostname in ("127.0.0.1", "localhost"), f
    assert re.fullmatch("[A-Za-z0-9_-]{43}", f["code_challenge"]) and len(f["state"]) >= 32, f
    if "deny" in f:
        return f["redirect_uri"] + "?" + urlencode({"error": "access_denied", "error_description": "The user said no.", "state": f["state"]})
    code = secrets.token_urlsafe(16) + "+/ é"
    codes[code] = f["code_challenge"], f["redirect_uri"]
    return f["redirect_uri"] + "?" + urlencode({"code": code, "state": f["state"]})


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *a):
        pass

    def answer(self, status, body=b"", type="application/json", **headers):
        body = body if isinstance(body, bytes) else json.dumps(body).encode()
        self.send_response(status)
        for k, v in dict(headers, **{"content-type": type, "content-length": str(len(body))}).items():
            self.send_header(k, v)
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        path, fields = urlsplit(self.path).path, {k: v[0] for k, v in parse_qs(urlsplit(self.path).query, keep_blank_values=True).items()}
        with lock:
            if path == "/authorize":
                return self.answer(302, location=authorize(fields))
            if path in ("/approve", "/deny"):
                [device] = [d for d in devices.values() if d["code"] == fields["code"]]
                device["approved"] = path == "/approve"
                return self.answer(200, {})
            if path == "/next":
                following.extend(fields["answers"].split(","))
                return self.answer(200, {})
            if path == "/keep":
                global keeps
                keeps = "off" not in fields
                return self.answer(200, {})
            if path == "/log":
                return self.answer(200, log)
            if path == "/expire":  # what was given out is no longer taken
                access.clear()
                if "all" in fields:
                    refresh.clear()
                return self.answer(200, {})
        self.answer(404, {})

    def do_POST(self):
        path, body = urlsplit(self.path).path, self.rfile.read(int(self.headers.get("content-length", 0)))
        if path.startswith("/v1/"):
            key = self.headers.get("authorization", "")[len("Bearer "):]
            with lock:
                good = access.get(key, 0) > time.time()
                log.append({"asked": path, "key": key, "good": good})
            if not good:
                return self.answer(401, {"error": {"type": "authentication_error", "message": "the token has expired"}})
            said = {"type": "message", "id": "msg_1", "role": "assistant", "content": [{"type": "output_text", "text": "hello"}]}
            events = [{"type": "response.output_text.delta", "output_index": 0, "delta": "hello"},
                      {"type": "response.output_item.done", "output_index": 0, "item": said},
                      {"type": "response.completed", "response": {"usage": {"input_tokens": 1, "output_tokens": 1}}}]
            return self.answer(200, "".join("data: %s\n\n" % json.dumps(e) for e in events).encode(), "text/event-stream")
        fields = {k: v[0] for k, v in parse_qs(body.decode()).items()}
        with lock:
            now = following.pop(0) if following and path == "/token" else ""
            if now == "hang" or now.isdigit() or path not in ("/device", "/token"):
                log.append({"path": path, "at": time.time(), "answered": now})
        if now == "hang":
            time.sleep(20)
        if now.isdigit():
            return self.answer(int(now), b"<html>Bad gateway</html>", "text/html", location="/elsewhere")
        with lock:
            if path == "/device":
                device, code = secrets.token_hex(8) + "+/=", secrets.token_hex(4).upper()
                devices[device] = {"code": code, "approved": None}
                return self.answer(200, {"device_code": device, "user_code": code, "verification_uri": "https://login.example.com/device", "interval": 0.05})
            try:
                rule("not_found", path == "/token")
                rule(now, not now)
                given = token(fields)
                log.append({"grant": fields["grant_type"], "at": time.time(), "given": given})
                self.answer(200, given)
            except Refused as e:
                log.append({"grant": fields.get("grant_type"), "at": time.time(), "refused": e.args[0]})
                self.answer(400, {"error": e.args[0]})


server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
server.daemon_threads = True
print(server.server_address[1], flush=True)
threading.Thread(target=server.serve_forever, daemon=True).start()
sys.stdin.read()
