"""Puts each of these faults into a copy of the library and checks that a test fails.

tests/faults.py MAKE-ARGUMENT... [--only NAME]
"""
import os, shutil, subprocess, sys

# name, file, what stands there, what the fault puts in its place, tests to run until one fails
FAULTS = [
    ("a decision is saved though another record came first", "store.sls",
     "[(and expected (not (= expected (state-n state)))) #f]", "", ["turn", "tree"]),
    ("the end of a turn empties the queue", "state.sls",
     "(state-with (next-turn s) [ended body])", "(state-with (next-turn s) [ended body] [pending '()])",
     ["next-step"]),
    ("a turn that ended still owes its reply", "state.sls",
     "[open? #f] [owed? #f]", "[open? #f]", ["next-step"]),
    ("an unknown outcome is passed over", "state.sls",
     "[(state-unknown? s)\n       (if", "[(and #f (state-unknown? s))\n       (if", ["next-step", "tools"]),
    ("a cancel stops whatever turn there is", "commands.sls",
     "[(not (= (or turn (state-turn s)) (state-turn s))) #f]", "", ["turn", "tree"]),
    ("a continue takes up whatever turn there is", "state.sls",
     '[("continue") (check-turn)]', '[("continue") (void)]', ["tree", "turn"]),
    ("a full disk fails what the loop saves", "store.sls",
     "(partition order-patient? orders)", "(values '() orders)", ["storage"]),
    ("a refusal of reasoning is forgotten", "conversation.sls",
     "(< (item-n i) (state-cut s))", "#f", ["turn"]),
    ("the prompt is made anew for each request", "loop.sls",
     "(items (context-system context))", 
     "(call-with-values (lambda () (system-prompt agent session now)) (lambda (texts problems) texts))",
     ["tree", "compaction"]),
    ("calls have the vendor's ids", "state.sls",
     '(format "c~a_~a" (json-ref (entry-body e) "asked") place)', "(tool-call-id part)", ["turn", "tools"]),
    ("a hook that raises allows", "calls.sls",
     "[(not (verdict? verdict)) (deny (hook-trouble (caar hooks) result))]",
     "[(not (verdict? verdict)) (loop (cdr hooks))]", ["tools"]),
    ("locks do not hold", "engine.sls",
     "[(or (not owner) (equal? owner me))", "[#t", ["tools"]),
    ("locks are lost with the agent", "opening.sls",
     "(for-each (lambda (session) (take-locks! agent session)) sessions)", "(void)", ["recovery"]),
    ("a tool's intent is not saved", "calls.sls",
     "(define (intend new)\n      (unless", "(define (intend new)\n      (unless #t", ["recovery", "tools"]),
    ("a call that was cut is run again", "calls.sls",
     "(let ([outcome (settle)])\n        (cond\n          [(outcome? outcome) outcome]",
     "(let ([outcome 'not-started])\n        (cond\n          [(outcome? outcome) outcome]", ["recovery"]),
    ("a watcher's last record is not compared", "commands.sls",
     "(equal? (stored-id known) id)", "#t", ["sessions"]),
    ("two agents open one folder", "system.sls",
     "(fx= 0 (c-flock fd lock-exclusive-nonblocking))", "#t", ["storage"]),
    ("a move is lost", "commands.sls",
     "(save! store session (state-n s) #f (list (moved s)) (place-branch place))", "(list 1)", ["tree"]),
    ("a move is made again", "commands.sls",
     "(define before (earlier agent session request))\n      (cond\n        [before (if",
     "(define before #f)\n      (cond\n        [before (if", ["tree"]),
    ("a move drops what waits", "state.sls",
     "(next-turn (add-spent s (get \"usage\") (get \"cost\")))",
     "(state-with (next-turn (add-spent s (get \"usage\") (get \"cost\"))) [pending '()])", ["next-step"]),
    ("a move stays on its branch", "state.sls",
     "(with-branch next there))", "next)", ["next-step"]),
    ("a fork copies the other branches too", "storage.sls",
     "AND (n IN (SELECT n FROM path) OR type IN", "AND (type <> 'forked' OR type IN", ["tree"]),
    ("the model is not told that files stayed", "tree.sls",
     "(define changed? (changed-after? (storage store) session (state-end branch)))", "(define changed? #f)",
     ["tree"]),
    ("a crash looks like a clean stop", "opening.sls",
     '[else "crash"]', '[else "stop"]', ["recovery"]),
]

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
COPY = os.path.join(ROOT, "build", "faults")


def run(arguments, test):
    made = subprocess.run(["make", "-s", *arguments, "run/tests/%s-test.sps" % test], cwd=COPY,
                          capture_output=True, text=True)
    if "problems" in made.stdout and " 0 problems" not in made.stdout:
        sys.exit("the fault does not compile:\n" + made.stdout[-3000:] + made.stderr[-3000:])
    return made.returncode == 0, made.stderr


def main(arguments):
    only = None
    if "--only" in arguments:
        at = arguments.index("--only")
        only = arguments[at + 1]
        del arguments[at:at + 2]
    shutil.rmtree(COPY, ignore_errors=True)
    os.makedirs(COPY)
    for name in ("src", "tests", "Makefile", "build.ss"):
        path = os.path.join(ROOT, name)
        (shutil.copytree if os.path.isdir(path) else shutil.copy2)(path, os.path.join(COPY, name))
    for name in ("host", "o2"):
        shutil.copytree(os.path.join(ROOT, "build", name), os.path.join(COPY, "build", name))
    missed = 0
    for name, file, old, new, tests in FAULTS:
        if only and only not in name:
            continue
        path = os.path.join(COPY, "src", "agent", file)
        whole = open(path).read()
        if whole.count(old) != 1:
            sys.exit("%r is %d times in %s" % (old, whole.count(old), file))
        open(path, "w").write(whole.replace(old, new))
        caught = None
        for test in tests:
            passed, said = run(arguments, test)
            if not passed:
                caught = (test, next((line for line in said.splitlines() if "FAIL in" in line or "ERROR in" in line), ""))
                break
        print("%-60s %s" % (name, "caught by %s: %s" % caught if caught else "NOT CAUGHT"), flush=True)
        missed += not caught
        open(path, "w").write(whole)
    shutil.rmtree(COPY)
    return missed


if __name__ == "__main__":
    sys.exit(1 if main(sys.argv[1:]) else 0)
