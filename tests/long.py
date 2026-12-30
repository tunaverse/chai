"""How long the main thread is held while a session of many records is opened."""

from chai import *

c = Chai("long", install=False)
c.lib("probe", read(TESTS + "/probe.sls"))
c.configure("(import (probe))\n")
c.start()
k = c.connect()
k.ask("create", session="old", about={"folder": c.home})
c.kill()
db = sqlite3.connect(c.data + "/sessions.db")
n = 1
rows = []
for i in range(5000):
    rows += [
        ("message", "k%d" % i, {"from": "user", "text": "x" * 1000}),
        ("asked", None, {"takes": [4 * i + 2], "turn": 4 * i + 3}),
    ]
    rows += [
        (
            "reply",
            None,
            {
                "asked": 4 * i + 3,
                "format": "stand-in",
                "vendor": "stand-in",
                "account": "none",
                "model": "stand-in",
                "served-model": "stand-in",
                "stop": "end",
                "parts": [{"type": "text", "text": "y" * 1000}],
                "tokens": 500,
            },
        ),
        ("turn-ended", None, {"why": "done", "waits": False}),
    ]
db.executemany(
    "INSERT INTO record(session, n, type, key, time, body) VALUES ('old', ?, ?, ?, 0, ?)",
    [(i + 2, t, key, json.dumps(b)) for i, (t, key, b) in enumerate(rows)],
)
db.commit()
db.close()
c.start()
k = c.connect()


def probe(name):
    k.ask("create", session=name, about={"folder": c.home})
    k.ask("send", session=name, id="m", text=script("x", [tool("probe")]))
    while True:
        r = [r["body"]["text"] for r in c.records(name) if r["type"] == "ended"]
        if r:
            return r[0]
        time.sleep(0.1)


probe("p1")
t = time.time()
k.ask("watch", session="old")
a = time.time() - t
k.until(lambda: len(k.records.get("old", [])) == 20001)
print("opened in %.2f s, and all 20,001 records shown after %.2f s" % (a, time.time() - t))
k.ask("send", session="old", id="new", text="hello")
k.until(lambda: k.records["old"][-1]["type"] == "turn-ended" and len(k.records["old"]) > 20001)
opened = probe("p2")
print(opened)
t = time.time()
k.ask("make-room", session="old", id="room", words="")
k.until(lambda: k.records["old"][-1]["type"] == "summary", 60)
print("ten million characters summarised after %.1f s" % (time.time() - t))
said = probe("p3")
print(said)
c.kill()
most = max(float(text.split("at most ")[1].split()[0]) for text in (opened, said))
assert most < 100, "the main thread was held for %s ms" % most
c.remove()
