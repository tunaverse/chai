"""Fills the disk under the program, again and again, and sometimes kills it while the disk is full. disk.py ROUNDS SEED"""
import random
from agent import *
rounds, seed = int(sys.argv[1]), int(sys.argv[2])
random.seed(seed)
base = tempfile.mkdtemp(prefix="chez-agent-disk-", dir="/tmp")
disk = os.path.join(base, "disk")
os.mkdir(disk)
# A small filesystem that outlives the agent, in a namespace of its own.
holder = subprocess.Popen(["unshare", "-Urm", "sh", "-c", 'mount -t tmpfs -o size=%s tmpfs "$1" && echo ready && exec sleep 1000' % os.environ.get("DISK", "48m"), "sh", disk],
                          stdout=subprocess.PIPE)
assert holder.stdout.readline() == b"ready\n"
seen = "/proc/%d/root%s" % (holder.pid, disk)
a = Agent(wrap=["nsenter", "-t", str(holder.pid), "-U", "-m", "--preserve-credentials"], XDG_DATA_HOME=disk)
sent, refused, failed_edits, waits, killed, longest = 0, 0, 0, 0, 0, 0
try:
    os.mkdir(seen + "/work")
    a.data = seen + "/chez-agent"
    a.serve()
    c = a.client()
    names = ["a", "b", "c", "d"]
    views, accepted = {n: View() for n in names}, {n: [] for n in names}
    for n in names:
        c.call("create", session=n, folder=disk + "/work")
        c.call("watch", session=n)
        open(seen + "/work/" + n, "w").write("start\n")

    def pump(seconds, stop=lambda: False):
        end = time.time() + seconds
        while time.time() < end and not stop():
            try:
                m = c.note(0.02)
                if "session" in m.get("params", {}):
                    views[m["params"]["session"]].take(m)
            except TimeoutError:
                pass

    def rest():
        return all(v.state and idle(v) for v in views.values())
    k = 0
    for i in range(rounds):
        for n in names:
            k += 1
            id = "m%d" % k
            text = script(id, [tool("bash", command="echo %s >> /tmp/%s-ran; sleep %.2f; echo out-%s" % (id, os.path.basename(base), random.choice([0, 0.1, 0.3]), id)),
                               tool("write", path=n, content="content of %s\n" % id * 200)], [tool("read", path=n)], words=random.choice([10, 60]))
            c.call("send", session=n, text=text, request=id)
            accepted[n].append(id)
            sent += 1
        pump(random.uniform(0, 0.4))
        try:
            with open(seen + "/filler", "wb", buffering=0) as f:
                while True:
                    f.write(b"x" * 512)
        except OSError:
            pass
        pump(random.uniform(0.3, 1))
        # What cannot be saved is not accepted, and says so at once.
        n, k = random.choice(names), k + 1
        start = time.time()
        try:
            c.call("send", session=n, text=script("m%d" % k), request="m%d" % k)
            accepted[n].append("m%d" % k)
        except Refused:
            refused += 1
        longest = max(longest, time.time() - start)
        pump(0.5)
        waits += any("nothing can be saved" in v.state.get("reason", "") for v in views.values())
        restart = random.random() < 0.3
        if restart:
            a.kill()
            killed += 1
            a.serve(wait=False)
            time.sleep(0.5)
        os.remove(seen + "/filler")
        if restart:
            a.wait()
            c = a.client()
            for n, v in views.items():
                v.live, v.state = {}, None
                c.call("watch", session=n, **v.place())
        pump(30, rest)
        assert rest(), {n: (v.state["activity"], v.state.get("reason"), [r["type"] for r in v.records[-5:]]) for n, v in views.items() if v.state}
    assert a.process.poll() is None
    a.kill()
    shutil.copytree(a.data, base + "/copy")
    a.data = base + "/copy"
    ran = open("/tmp/%s-ran" % os.path.basename(base)).read().split()
    assert len(ran) == len(set(ran)), "a command ran twice"
    for n, v in views.items():
        rows = a.records(n)
        assert rows == v.records and not v.problems, v.problems
        acked = [x for r in rows if r["type"] == "message" for p in r["body"]["reply"]["parts"] if p.get("text", "").startswith("ack:") for x in p["text"][4:p["text"].index(";")].split(",") if x]
        assert acked == accepted[n], (acked, accepted[n])
        last = "start\n"
        for r in rows:
            if r["type"] != "tool-result":
                continue
            b = r["body"]
            if b["name"] == "bash":
                assert b["outcome"] in ("done", "failed") and ("out-" in text_of(b["parts"]) or "No space" in text_of(b["parts"]) or "no space" in text_of(b["parts"]) or "exit status" in text_of(b["parts"])), b
            if b["name"] == "write":
                failed_edits += b["outcome"] == "failed"
                assert b["outcome"] in ("done", "failed"), b
            if b["name"] == "read" and b["outcome"] == "done":
                body = text_of(b["parts"]).splitlines()
                assert len(set(body)) == 1 and len(body) in (1, 200), "a file cut short"
    print("ok: %d rounds, %d messages, %d refused while full, %d writes failed and left the file whole, agent killed while full %d times, state said so %d times, slowest refusal %.2f s"
          % (rounds, sent, refused, failed_edits, killed, waits, longest))
    print("log:", len(a.logged().splitlines()), "lines")
finally:
    a.kill()
    if "-v" in sys.argv:
        print(a.logged()[-1500:])
    a.vendor.stop()
    holder.kill()
    holder.wait()
    shutil.rmtree(base, ignore_errors=True)
    if os.path.exists("/tmp/%s-ran" % os.path.basename(base)):
        os.remove("/tmp/%s-ran" % os.path.basename(base))
    shutil.rmtree(a.base, ignore_errors=True)
