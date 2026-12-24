"""Puts each of these faults into a copy of the sources and checks that a test fails. A test named case:NAME is one of the
program's.

tests/faults.py MAKE-ARGUMENT... [--only PATTERN]
"""
import os, re, shutil, subprocess, sys

# name, file, what stands there, what the fault puts in its place, tests to run until one fails, and, when the fault's own
# sign is that something never comes, what the test then says
PROGRAM = "../../../plugins/"

FAULTS = [
    ("a decision is saved though another record came first", "store.sls",
     "[(and expected (not (= expected (state-n state)))) #f]", "", ["turn", "tree"]),
    ("the end of a turn empties the queue", "state.sls",
     "(state-with (next-turn s) [ended body]", "(state-with (next-turn s) [ended body] [pending '()]",
     ["next-step"]),
    ("a turn that ended still owes its reply", "state.sls",
     "[open? #f] [owed? #f]", "[open? #f]", ["next-step"]),
    ("an unknown outcome is passed over", "next-step.sls",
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
     "(context-system context)",
     "(call-with-values (lambda () (prompt-sections engine session now)) (lambda (sections problems) (map cdr sections)))",
     ["tree", "compaction"]),
    ("calls have the vendor's ids", "state.sls",
     '(format "c~a_~a" (json-ref (entry-body e) "asked") place)', "(tool-call-id part)", ["turn", "tools"]),
    ("a hook that raises allows", "calls.sls",
     "(lambda (trouble hook judged next) (deny trouble))",
     "(lambda (trouble hook judged next) (next judged))", ["tools"]),
    ("locks do not hold", "core.sls",
     "[(or (not owner) (equal? owner me))", "[#t", ["tools"]),
    ("locks are lost with the engine", "opening.sls",
     "(for-each (lambda (session) (take-locks! engine session)) sessions)", "(void)", ["recovery"]),
    ("a tool's intent is not saved", "calls.sls",
     '(list (draft "tool-started" (object (field "call" (attempt-id a)) intent (said-first s a))))', "'()", ["recovery", "tools"]),
    ("a call that was cut is run again", "calls.sls",
     "(let ([outcome (settle a call)])\n      (cond\n        [(outcome? outcome) outcome]",
     "(let ([outcome 'not-started])\n      (cond\n        [(outcome? outcome) outcome]", ["recovery"]),
    ("a watcher's last record is not compared", "commands.sls",
     "(equal? (stored-id known) id)", "#t", ["sessions"], "all came again"),
    ("two engines open one folder", "system.sls",
     "(fx= 0 (c-flock fd lock-exclusive-nonblocking))", "#t", ["storage"]),
    ("a move is lost", "commands.sls",
     "(save! store session (state-n s) (list (moved s)) (place-branch place))", "(list 1)", ["tree"]),
    ("a move is made again", "commands.sls",
     "(define before (earlier engine session request))\n      (cond\n        [before (if",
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
    ("a call that has just ended is asked what became of it", "calls.sls",
     "(if (as-it-was? engine session c)", "(if #t", ["tools"]),
    ("a crash looks like a clean stop", "opening.sls",
     '[else "crash"]', '[else "stop"]', ["recovery"]),
    ("a session whose last record is a label is taken for finished", "storage.sls",
     "AND type NOT IN ('label', 'notice', 'usage')\n              ORDER BY n DESC LIMIT 1)\n         WHERE NOT (r.type = 'created'",
     "ORDER BY n DESC LIMIT 1)\n         WHERE NOT (r.type IN ('created', 'label')", ["recovery"],
     "in labelled"),
    ("a client's old connection takes the new one's place away", "presence.sls",
     "(when (and now (eq? (cdr now) send))", "(when now", ["case:a_client_that_has_tools"], "no tool-call"),
    ("a client's new process is taken for the old one", "client-tools.sls",
     "[(and now run (not (string=? (car now) run)))", "[(and #f now run (not (string=? (car now) run)))", ["case:a_client_that_has_tools"], "'activity': 'working'"),
    ("a client that has a tool is not told that its result is saved", "calls.sls",
     "(tell-result-saved! engine session id)", "(void)", ["case:a_client_that_has_tools"], "no tool-saved"),
    ("a part can name any file", "files.sls",
     "[(and (content-name? name) (file-exists? (file-path folder name)))", "[(file-exists? (file-path folder name))",
     ["case:what_is_asked_wrongly"]),
    ("half an init.ss is enough", "../../../program/chai/main.sls",
     "(failed-plugins registry)))\n                 problem)", "(failed-plugins registry)))\n                 #f)", ["case:an_init_that_does_not_load"]),
    ("a command's missing folder means that it never ran", PROGRAM + "bash/src/chai/tools/bash.sls",
     """(unknown
           "The folder that held this command's state is gone, so it is not known whether it ran.")""", "'not-started",
     ["case:a_missing_command_folder"], "'activity': 'idle'"),
    ("a command that is found running is started again", PROGRAM + "bash/src/chai/tools/bash.sls",
     "(guard (c [(i/o-error? c) #f]) (mkdir (claim folder)) #t)", "#t", ["case:commands_outlive_the_agent"]),
    ("a command that was killed is taken to have failed", PROGRAM + "bash/src/chai/tools/bash.sls",
     '[gone? (in-doubt folder "The command was started', '[gone? (failed "The command was started', ["case:a_command_killed_with_the_agent"],
     "'activity': 'idle'"),
    ("files are written over in place", PROGRAM + "files/src/chai/tools/files.sls",
     "[over? (and stat (> (car stat) 1))]", "[over? (and stat #t)]", ["case:a_kill_at_each_step_of_a_change"]),
    ("a file with other names is replaced", PROGRAM + "files/src/chai/tools/files.sls",
     "[over? (and stat (> (car stat) 1))]", "[over? #f]", ["files"]),
    ("a half-written file is left so", PROGRAM + "files/src/chai/tools/files.sls",
     "(and (get \"over\") now", "(and #f now", ["case:a_kill_at_each_step_of_a_change"], "'activity': 'waiting'"),
    ("what is no UTF-8 is written back as something else", PROGRAM + "files/src/chai/tools/files.sls",
     "(unless (bytevector=? rest (string->utf8 text))\n        (error 'path \"this file is not", "(unless #t\n        (error 'path \"this file is not", ["files"]),
    ("the end of work starts a turn after a cancel", "state.sls",
     "[quiet? (or (state-quiet? s) (not (equal? (get \"reason\") \"done\")))]", "", ["next-step"]),
    ("the end of work goes on with what a move left", "state.sls",
     "[to-move? #f] [quiet? #t]", "[to-move? #f]", ["work"]),
    ("the end of work is told again and again", "state.sls",
     "[told (cons (get \"news\") (state-told s))]", "", ["next-step"]),
    ("the end of work is told where its start is not shown", "state.sls",
     "(and (member (news-work n) (state-shown s)) (not", "(and #t (not", ["next-step"]),
    ("work is told to end with its turn", "calls.sls",
     "(if (work-of s a)\n          (attempt-stopped? a)", "(if (work-of s a)\n          (state-cancelled? s)", ["work"]),
    ("the locks of work are free after a restart", "calls.sls",
     "(for-each (lambda (key) (hold-lock! engine session (work-call w) key)) (attempt-locks a))", "(void)", ["work"]),
    ("the folder of work is taken away in a restart", "opening.sls",
     "(append (map call-state-id (open-calls state)) (map work-call (state-works state)))", "(map call-state-id (open-calls state))", ["case:work_that_goes_on"]),
    ("work is forgotten in a restart", "opening.sls",
     "(append (filter (lambda (session) (works-left? engine session)) resting) sessions)", "sessions", ["work"], "the work ends"),
    ("Chai ends although work goes on", "server.sls",
     " (not (calls-at-work? engine))", "", ["sessions"]),
    ("an end that is not known starts a turn", "state.sls",
     "(not (member (get \"outcome\") '(\"unknown\" \"cancelled\")))", "#t", ["next-step", "work"]),
    ("the user is not told of an end on another branch", "calls.sls",
     "[(and (not (work-begun w)) (not (member name (state-shown s))))", "[#f", ["work"]),
    ("a child is finished before its work is", "sessions.sls",
     "(and (idle? state) (null? (state-works state)))", "(idle? state)", ["bash"]),
    ("a command in the background of a child has no time limit", PROGRAM + "bash/src/chai/tools/bash.sls",
     "(not (call-in-background? call)) (awaited?)", "(not (call-in-background? call))", ["bash"], "does not come to rest"),
    ("a command that goes on keeps its first time limit", PROGRAM + "bash/src/chai/tools/bash.sls",
     "(or (cdr (assoc \"asked\" data)) (not (call-in-background? call)) (awaited?))", "#t", ["bash"]),
    ("a child that asks its parent leaves it waiting", "calls.sls",
     "[(and under-way\n                ((under", "[under-way (void)]\n          [(and under-way\n                ((under", ["subagents"], "does not come to rest"),
    ("a question that has its answer is told as open", "loop.sls",
     "(and (not (eq? (news-about news) 'ended)) (not (still-asked?)))", "#f", ["subagents"]),
    ("an agent that is asked again is paid for twice", "calls.sls",
     "(let ([earlier (and old (number? (cdr f)) (json-ref old (car f)))])", "(let ([earlier #f])", ["subagents"]),
    ("an agent with its parent's conversation has another prompt", "loop.sls",
     "[(state-borrowed? s) '()]\n", "", ["subagents"]),
    ("an agent with its parent's conversation has other tools", "loop.sls",
     "(and (not (state-borrowed? s)) (tool-difference engine session s))", "(tool-difference engine session s)", ["subagents"]),
    ("such an agent may use what its parent may", "calls.sls",
     "[(and (state-borrowed? state) (not (tool-named name (offered))))", "[#f", ["subagents"]),
    ("a copy names its work as the original did", "state.sls",
     "(if (equal? (get \"outcome\") \"running\")\n               (state-with s [work-number (max (state-work-number s) (number-of (get \"work\")))]",
     "(if (equal? (get \"outcome\") \"running\")\n               (state-with s [work-number (+ 1 (state-work-number s))]", ["work"]),
    ("the time that a turn waits for its user counts", "state.sls",
     "(if (and began since (null? requests)) (+ began (max 0 (- time since))) began)", "began", ["next-step", "subagents"]),
    ("a call that another makes is not judged", "calls.sls",
     "(case status [(new) 'check] [(allowed) 'start] [else 'settle])", "(case status [(new allowed) 'start] [else 'settle])", ["plugins"], "both ask"),
    ("a call that another made is made again", "calls.sls",
     "[(call-state-done? c) (saved-outcome engine session id)]\n", "", ["plugins"], "does not come to rest"),
    ("a tool is told to end with other arguments than it began with", "calls.sls",
     "(or (attempt-changed a) (call-state-arguments c) '())", "(or (call-state-arguments c) '())", ["plugins"]),
    ("a hidden message leaves two replies in a row", "conversation.sls",
     "(if from all (with-turns-of-the-user all (summary-before s from)))", "all", ["work"]),
    ("what is imported goes on by itself", "commands.sls",
     "(if (as-it-was? state) '() (list (draft \"resumed\" (object (field \"after\" \"import\")))))", "'()", ["sessions"]),
    ("what is imported allows what it did elsewhere", "commands.sls",
     "session (without-permissions engine records)", "session records", ["rules"]),
    ("a yes for longer stands for whatever a program destroys", PROGRAM + "rules/src/chai/shell.sls",
     "(append shells runners interpreters destroyers declarers)", "(append shells runners interpreters declarers)", ["shell"]),
    ("records can name any file", "commands.sls",
     "(or (not name) (content-name? name))", "#t", ["sessions"]),
    ("a session that had no model never gets one", "loop.sls",
     "(or (new? \"provider\") (new? \"model\"))", "#f", ["settings"]),
    ("a plugin at a commit is that of the main branch", "../manager.sls",
     "(or commit trial (used-commit url place))", "(or trial (used-commit url place))", ["manager"]),
    ("a plugin is updated whenever Chai starts", "../manager.sls",
     "(or (commit-of repository used)", "(or (begin (fetch! url repository) #f)", ["manager"]),
    ("an update that does not load is used", "../manager.sls",
     "[(null? with-new) #f]", "[#t #f]", ["manager"]),
    ("a project takes a plugin without its commit", "../manager.sls",
     "(when (and (project-folder-here) (not", "(when (and #f (not", ["agents"]),
    ("of two libraries of one name the first is taken", "../manager.sls",
     "[(and owner (not (string=? owner folder)))", "[#f", ["manager"]),
    ("a plugin gets an older library than it needs", "../manager.sls",
     "[(loaded? (vector-ref have 2))", "[#f", ["manager"]),
    ("the libraries of a plugin that is turned off stay", "../manager.sls",
     "(undone-with-plugin! 'load-plugin (lambda () (remove-source! source))))", "(void))", ["manager"]),
    ("a copy stops at a call that an import had asked about again", "state.sls",
     "'(new asked allowed)", "'(new)", ["sessions"]),
    ("a message to work is sent again after a crash", PROGRAM + "subagents/src/chai/tools/work.sls",
     "(message-work! session name text (call-id call))", "(message-work! session name text)", ["recovery"]),
    ("a fork has the work of the original", "state.sls",
     "[works '()] [news '()]\n           [quiet? #f]", "[quiet? #f]", ["next-step"]),
    ("the model is not told of another agent", "loop.sls",
     "[(equal? (state-agent-told s) (state-agent-mark s))\n", "[#t\n", ["settings"]),
    ("a question that holds does not", "next-step.sls",
     "[(and (state-holding? s) (not (state-setting s \"unattended\"))) '()]", "", ["next-step", "agents"]),
    ("a project's own things are used without a question", PROGRAM + "projects/src/chai/projects.sls",
     "(filter (lambda (f) (eq? (decided f) 'yes)) (projects-of folder home))", "(projects-of folder home)", ["agents"]),
    ("a no to a folder is one to those below it", PROGRAM + "projects/src/chai/projects.sls",
     "[(string=? nearest folder) 'no]\n      [else #f]", "[else 'no]", ["agents"]),
    ("a rule that allows lifts one that denies", PROGRAM + "rules/src/chai/rules.sls",
     "[(pair? denied) (deny (refusal (car denied)))]", "[(and (pair? denied) (null? allowed)) (deny (refusal (car denied)))]", ["rules"]),
    ("the first rule that matches counts", PROGRAM + "rules/src/chai/rules.sls",
     "      (reverse rules)))", "      rules))", ["rules"]),
    ("only the first command of a line is judged", PROGRAM + "rules/src/chai/rules.sls",
     "(map subject-of parts))]", "(list (subject-of (car parts))))]", ["rules"]),
    ("a line that cannot be split passes", PROGRAM + "rules/src/chai/rules.sls",
     "(and (not (subject-clear? subject)) (find pattern-that-stops rules))", "#f", ["rules"]),
    ("a pattern lets through a line that cannot be split", PROGRAM + "rules/src/chai/rules.sls",
     "(or (string=? pattern \"*\") (string=? pattern text))", "(command-matches? pattern text)", ["rules"]),
    ("a rule does not see through a link", PROGRAM + "rules/src/chai/rules.sls",
     "(if (string=? path real) (list path) (list path real))", "(list path)", ["rules"]),
    ("a child is judged without its parent", PROGRAM + "rules/src/chai/rules.sls",
     "(cons session (if parent (session-line parent) '()))", "(list session)", ["rules"]),
    ("an answer for the session is forgotten", PROGRAM + "rules/src/chai/rules.sls",
     "(remp (lambda (s) (answered? answers (saying-subject s) (session-folder session))) (those \"ask\"))", "(those \"ask\")", ["rules"]),
    ("always is offered where a rule asked", PROGRAM + "rules/src/chai/rules.sls",
     "(and (not by-rule) (for-all values patterns))", "(for-all values patterns)", ["rules"]),
    ("a saved rule holds everywhere", PROGRAM + "rules/src/chai/rules.sls",
     "(filter (lambda (r) (within? folder (car r))) (cdr read))", "(cdr read)", ["rules"]),
    ("a hook lifts a denial", "calls.sls",
     "[(eq? (verdict-kind said) 'deny) said]", "[(eq? (verdict-kind said) 'deny) (loop (cdr hooks) said)]", ["rules"]),
    ("an answer is saved though it could not be acted on", "commands.sls",
     "(lambda (trouble hook value next) (refuse 'refused trouble))", "(lambda (trouble hook value next) (next value))", ["rules"]),
    ("the rule that let a call through is not saved", "calls.sls",
     "(optional \"rule\" (attempt-rule a))", "", ["rules"]),
    ("a message's settings stay", "state.sls",
     "(if first (own-settings first) '())", "(if first (own-settings first) (state-own s))", ["next-step"]),
    ("the agent's settings come before the user's", "state.sls",
     "(only (state-by-hand s) chosen)", "'()", ["next-step", "settings"]),
    ("a record of a later program that may be ignored loses its place", "store.sls",
     "(make-entry (stored-n row) (stored-id row) (stored-parent row) #f '() (stored-time row))", "(make-entry (stored-n row) (stored-id row) #f #f '() (stored-time row))",
     ["storage"]),
    ("a hidden reply leaves its results", "state.sls",
     "(or (and (item-asked i) (member (item-asked i) replies))", "(or #f", ["next-step", "work"]),
    ("what was hidden is sent in the old context", "state.sls",
     "[stale (and (state-context s) \"hidden\")]", "", ["next-step", "work"]),
    ("what a hook made of the arguments is not saved", "calls.sls",
     "(replace-fields (introduction s c) (optional \"arguments\" (attempt-changed a)))", "(introduction s c)", ["plugins"]),
    ("a plugin that fails leaves what it registered", "registry.sls",
     "(partition (lambda (e) (of-it? (entry-plugin e))) (registry-entries registry))", "(partition (lambda (e) #f) (registry-entries registry))", ["loading"]),
    ("a plugin that was taken back can still register", "registry.sls",
     "(unless (eq? (plugin-state plugin) 'on)", "(unless #t", ["loading"]),
    ("a plugin takes the name that another has", "registry.sls",
     "    (when other\n", "    (when (and #f other)\n", ["loading"]),
    ("a project's hook takes the place of the user's", "registry.sls",
     "(or (memq kind looked-up) (eq? (entry-plugin e) (entry-plugin old)))", "#t", ["loading"]),
    ("a plugin that is required is left out like any other", "registry.sls",
     "(when (or required? (registry-from registry))", "(when #f", ["loading"]),
    ("any plugin can turn another off", "registry.sls",
     "(unless (and (own? plugin) (not (registry-from registry)))", "(unless #t", ["loading"]),
    ("a mode that went with its plugin is not missed", "registry.sls",
     "(if failed? values (lambda (name) (find-provider registry name))) (lambda (name) (find-agent registry name))\n        (lambda (name) (find-mode registry name))))",
     "(if failed? values (lambda (name) (find-provider registry name))) (lambda (name) (find-agent registry name))\n        values))", ["loading"]),
    ("the rules of a plugin's settings take the place of the user's", "registry.sls",
     "(cons (registry-own registry) (registered-plugins registry))", "(let ([all (registered-plugins registry)]) (if (null? all) (list (registry-own registry)) all))", ["loading"]),
    ("an agent's own field goes on to those that it starts", "sessions.sls",
     "(session-settings-only registry\n", "(values\n", ["settings"]),
    ("a summary keeps what it does not cover", "loop.sls",
     "(and kept (member (cdr kept) places))", "kept", ["plugins"], "does not come to rest"),
    ("the first hook of a summary counts", "loop.sls",
     "(lambda (said hook so-far next) (if (denial? said) said (next said)))", "(lambda (said hook so-far next) said)", ["plugins"]),
    ("what a tool of begun work is about to do is not saved", "calls.sls",
     '[work (list (draft "work-started" (object (field "work" (work-name work)) intent)))]', "[work '()]", ["work", "recovery"], "it runs|the work ends"),
    ("begun work is asked after though it never began", "calls.sls",
     "(if (and (work-begun w) (not-started? w)) 'start 'settle)", "'settle", ["work", "recovery"]),
    ("a stop of what has not begun is only told", "calls.sls",
     "(unless (and (begun-call? (attempt-call a)) (end-work!", "(unless (and #f (end-work!", ["work"]),
    ("begun work is told on each branch", "state.sls",
     "(cons (get \"news\") (state-told-once s))\n", "(state-told-once s)\n", ["next-step"]),
    ("work that is only for the user is told to the model", "state.sls",
     "(or (equal? (begun-end (work-begun (news-begun n))) \"shown\") (member", "(or #f (member", ["next-step"]),
    ("what a plugin begins is judged by nobody", "calls.sls",
     '[(equal? (json-ref origin "kind") "user") arguments]', "[#t arguments]", ["rules"]),
    ("an import has its work go on", "commands.sls",
     "(append (ends-of-what-began state)", "(append '()", ["sessions"]),
    ("a plugin's settings count before the user's", "registry.sls",
     "(defaults-in (append own others))", "(defaults-in (registry-entries layer))", ["loading"]),
    ("a plugin trusts a project", PROGRAM + "projects/src/chai/projects.sls",
     "[(and allowed? (not (may-allow?", "[(and #f allowed? (not (may-allow?", ["agents"]),
    ("a project's plugin brings libraries that nobody was shown", "../manager.sls",
     "(and brings? (not pinned?) (project-folder-here))", "#f", ["agents"]),
    ("what a tool began is given up while its plugin fails", "calls.sls",
     "(some-failed? (registry-of (attempt-engine a) state))", "#f", ["loading"]),
    ("work before the first request knows no mode", "core.sls",
     "(if (pair? (state-configured state)) state (with-configuration (registry-to-show engine (state-folder state)) state))", "state", ["docs"]),
    ("line endings are lost", PROGRAM + "files/src/chai/tools/files.sls",
     "(if (eq? ending 'return) (with-returns new) new)", "new", ["files"]),
]

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
COPY = os.path.join(ROOT, "build", "faults")


def failure(said):
    """The first failure that says what is wrong. One that only says that something took too long can have any cause."""
    lines, late = said.splitlines(), None
    for i, line in enumerate(lines):
        if "FAIL in" in line or "ERROR in" in line or "FAIL  " in line:
            if re.search("TimeoutError|it never came|does not come to rest", line + "".join(lines[i + 1:i + 2])):
                late = late or line + " ".join(lines[i + 1:i + 2])
            else:
                return line, late
    return None, late


def run(arguments, test):
    what = ["cases", "ONLY=" + test[5:]] if test.startswith("case:") else ["run/tests/%s-test.sps" % test]
    made = subprocess.run(["make", "-s", *arguments, *what], cwd=COPY, capture_output=True, text=True)
    if test.startswith("case:") and "FAIL " not in made.stdout and made.returncode != 0:
        sys.exit("the case did not run:\n" + made.stdout[-2000:] + made.stderr[-2000:])
    if "problems" in made.stdout and " 0 problems" not in made.stdout:
        sys.exit("the fault does not compile:\n" + made.stdout[-3000:] + made.stderr[-3000:])
    return made.returncode == 0, made.stderr + made.stdout


def main(arguments):
    only = None
    if "--only" in arguments:
        at = arguments.index("--only")
        only = arguments[at + 1]
        del arguments[at:at + 2]
    shutil.rmtree(COPY, ignore_errors=True)
    os.makedirs(COPY)
    for name in ("src", "program", "plugins", "docs", "tests", "Makefile", "build.ss"):
        path = os.path.join(ROOT, name)
        (shutil.copytree if os.path.isdir(path) else shutil.copy2)(path, os.path.join(COPY, name))
    for name in ("host", "net", "o2", "exe", "tests", "process"):
        shutil.copytree(os.path.join(ROOT, "build", name), os.path.join(COPY, "build", name))
    missed = 0
    for name, file, old, new, tests, *sign in FAULTS:
        if only and not re.search(only, name):
            continue
        path = os.path.join(COPY, "src", "chai", "engine", file)
        whole = open(path).read()
        if whole.count(old) != 1:
            sys.exit("%r is %d times in %s" % (old, whole.count(old), file))
        open(path, "w").write(whole.replace(old, new))
        caught = late = None
        for test in tests:
            passed, said = run(arguments, test)
            if not passed:
                found, too_late = failure(said)
                late = late or too_late
                found = found or (too_late if sign and too_late and re.search(sign[0], too_late) else None)
                if found:
                    caught = (test, found)
                    break
        print("%-60s %s" % (name, "caught by %s: %s" % caught if caught else "NOT CAUGHT, only late: %s" % late if late else "NOT CAUGHT"), flush=True)
        missed += not caught
        open(path, "w").write(whole)
    shutil.rmtree(COPY)
    return missed


if __name__ == "__main__":
    sys.exit(1 if main(sys.argv[1:]) else 0)
