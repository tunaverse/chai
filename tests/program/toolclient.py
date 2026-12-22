#!/usr/bin/env python3
"""A client that owns tools. It keeps each call's result until the agent says it is saved. toolclient.py SOCKET CONTROL EFFECTS"""
import random, sys, threading
from agent import *
path, control, effects = sys.argv[1:4]
run, calls, offered = str(os.getpid()), {}, {}


def work(client_of, p):
    k, token = (p["session"], p["call"]), p["arguments"]["token"]
    with open(effects, "a") as f:
        f.write("start %s\n" % token)
    time.sleep(random.choice([0, 0.02, 0.1]))
    with open(effects, "a") as f:
        f.write("end %s\n" % token)
    calls[k] = "result-of-" + token
    try:
        client_of[0].send("tool-result", session=p["session"], call=p["call"], text=calls[k])
    except (Gone, IndexError):
        pass


current = [None]
while True:
    try:
        c = Client(path, instance="editor", run=run)
        current[0], offered = c, {}
        while True:
            wanted = json.load(open(control))
            for s, tools in wanted.items():
                if offered.get(s) != tools:
                    try:
                        c.call("offer-tools", session=s, tools=tools)
                        offered[s] = tools
                    except Refused:
                        pass
            try:
                m = c.note(0.03)
            except TimeoutError:
                continue
            if m.get("method") == "tool-call":
                k = (m["params"]["session"], m["params"]["call"])
                if k not in calls:
                    calls[k] = None
                    threading.Thread(target=work, args=(current, m["params"]), daemon=True).start()
                elif calls[k]:
                    c.send("tool-result", session=k[0], call=k[1], text=calls[k])
            elif m.get("method") == "tool-saved":
                calls.pop((m["params"]["session"], m["params"]["call"]), None)
    except (Gone, Refused, ValueError):
        time.sleep(0.02)
