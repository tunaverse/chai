"""Breaks one property at a time in a copy of the plugins, and runs the test that is to notice it. mutants.py [NAME ...]
Linux only."""

import os, resource, shutil, signal, subprocess, sys, tempfile

# As chai.py: nothing that is started can write a file without end.
resource.setrlimit(resource.RLIMIT_FSIZE, (300 * 1024 * 1024,) * 2)

TESTS = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(TESTS)
ROOT = os.environ.get("CHAI_ROOT") or tempfile.mkdtemp(prefix="chai-breaks-", dir="/tmp")
S, DB, MEM, ST, T, B, SUB = (
    "sessions/src/sessions.sls",
    "sessions/src/sessions/database.sls",
    "sessions/src/sessions/memory.sls",
    "sessions/src/sessions/state.sls",
    "tools/src/tools.sls",
    "bash/src/bash.sls",
    "subagents/src/subagents.sls",
)
SV, START, SERVICE, C = (
    "server/src/server.sls",
    "server/src/server/start.sls",
    "server/src/server/service.sls",
    "compaction/src/compaction.sls",
)
CLIENT = "server/src/server/client.sls"
KILL = ["kill.py", "7", "200"]
TREE = lambda case: ["tree_cases.py", case]
CASE = lambda case: ["cases.py", case]
COMMANDS = lambda case: ["commands.py", case]
SERVED = lambda case: ["service.py", case]
FAULT = lambda case: ["faults.py", case]
MUTANTS = {
    "a-failed-move-holds-the-news": (
        ["conversation.py", "a_move_that_fails_keeps_no_news_back"],
        ST,
        "(state-with s [moving #f] [stopping? (and stopped? (state-waits? s))]",
        "(state-with s [moving #f] [held? #t] [stopping? (and stopped? (state-waits? s))]",
    ),
    "freed-task-stays-ended": (
        FAULT("free_of_a_loop_in_a_session_s_own_task"),
        MEM,
        "(join-task driving)\n            (again)",
        "(join-task driving)",
    ),
    "one-failed-accept-ends-listening": (FAULT("out_of_files_and_back"), SV, "(loop #t)]))))", "(void)]))))"),
    "idle-sessions-stay": (FAULT("sessions_leave_memory"), S, "(timers:run-after 1 (lambda ()", "(void (lambda ()"),
    "output-without-limit": (
        FAULT("output_has_a_limit"),
        B,
        "[(> size most)\n         (unless",
        "[#f\n         (unless",
    ),
    "output-kept-for-ever": (FAULT("old_output_goes"), B, "(delete-file path)))\n  (for-each", "(void)))\n  (for-each"),
    "command-before-its-claim-is-on-the-disk": (
        FAULT("on_the_disk_before_the_command_runs"),
        B,
        "      (sync! folder)\n",
        "",
    ),
    "published-before-it-is-read": (
        FAULT("messages_while_a_session_is_opened"),
        MEM,
        "(sessions/database:writer-records id (state:state-n read)))]",
        "'())]",
    ),
    "clients-keys-among-chais": (
        FAULT("client_ids_are_apart_from_chai_s_keys"),
        SV,
        '(string-append "client:" (%need request "id" string?))',
        '(%need request "id" string?)',
    ),
    "same-stop-answered-otherwise": (
        FAULT("the_same_again"),
        S,
        "(and (sessions/database:keyed-record id key) #t)",
        "#f",
    ),
    "client-forgets-what-was-not-saved": (
        FAULT("the_client_sends_again_what_was_not_saved"),
        CLIENT,
        "         (%send-again!)\n",
        "",
    ),
    "late-piece-is-shown": (
        FAULT("a_late_piece_is_not_shown"),
        MEM,
        "(when (eqv? asked (state:state-asked (state s)))",
        "(when #t",
    ),
    "sleep-counts": (FAULT("time_asleep_does_not_count"), B, "(min 1 (- now looked))", "(- now looked)"),
    "lock-on-a-file-for-reading": (
        FAULT("locks_as_on_nfs"),
        B,
        "(open-file-output-port (%output folder) (file-options no-create no-truncate))",
        "(open-file-input-port (%output folder))",
    ),
    "act-before-saving": (
        KILL,
        T,
        "(sessions:save-start! (call-session call) (call-id call))\n"
        "          (call-started?-set! call #t)\n          (in-tool (%tool-run tool))",
        "(let ([o (in-tool (%tool-run tool))]) (sessions:save-start! (call-session call) (call-id call))"
        " (call-started?-set! call #t) o)",
    ),
    "run-again-what-began": (
        KILL,
        T,
        "[(%tool-resume tool) => in-tool]\n      [else",
        "[(or (%tool-resume tool) (%tool-run tool)) => in-tool]\n      [else",
    ),
    "command-without-claim": (KILL, B, "(if (or (= 0 (%last-try (%folder call))) (%claimed? folder))", "(if #t"),
    "command-lost-with-chai": (
        KILL,
        B,
        "    (if (or (= 0 (%last-try (%folder call))) (%claimed? folder))\n"
        "        (%run call)\n        (%go-on call folder #f))",
        '    (tools:failed "lost")',
    ),
    "message-key-ignored": (KILL, MEM, "(define done? (and once", "(define done? (and #f once"),
    "message-taken-again": (KILL, ST, "[inbox left]", "[inbox (if (null? takes) left (append taken left))]"),
    "nothing-goes-on-after-start": (KILL, DB, 'WHERE busy = 1")', 'WHERE busy = 2")'),
    "answer-before-it-is-saved": (
        KILL,
        SV,
        '(sessions:send! (session) (key) "user" (text) #f pictures after?)',
        "(let ([id (session)] [key (key)] [text (text)]) (fork-task (lambda (restore)"
        ' (sleep (make-time (quote time-duration) 50000000 0)) (sessions:send! id key "user" text #f pictures after?))))',
    ),
    "end-of-child-untold": (KILL, SUB, "(advice-add! sessions:ending-records %tell-parent)", ""),
    # What the other tests are to notice.
    "command-dies-with-chai": (
        CASE("command_outlives_chai"),
        B,
        "    (if (or (= 0 (%last-try (%folder call))) (%claimed? folder))\n",
        "    (%stop call)\n    (if (or (= 0 (%last-try (%folder call))) (%claimed? folder))\n",
    ),
    "nothing-goes-on-after-restart": (CASE("restart_to_change_a_plugin"), DB, 'WHERE busy = 1")', 'WHERE busy = 2")'),
    "client-told-twice": (CASE("client_stops_and_starts"), SV, '(%may request "after" %count? 0)', "0"),
    "reply-shown-from-its-middle": (
        CASE("client_stops_and_starts"),
        SV,
        '(%may request "after" %count? 0) #f 0)',
        '(%may request "after" %count? 0) (sessions:asked (%open id)) 9)',
    ),
    "news-wakes-a-stopped-parent": (
        CASE("subagent_and_its_people"),
        ST,
        "(and (pair? (to-take s)) (not (state-held? s)))",
        "(pair? (to-take s))",
    ),
    "told-while-somebody-below-works": (
        CASE("subagent_and_its_people"),
        ST,
        "(pair? (state-background s)) (state-waits? s)",
        "(pair? (state-background s))",
    ),
    "claim-does-not-say-whose": (
        CASE("killed_twice_before_it_began"),
        B,
        '(equal? (host-read-link claim) "chai")',
        "#f",
    ),
    "place-goes-on-with-what-was-left": (
        TREE("the_tree"),
        ST,
        "[branch b] [moving #f]",
        "[moving #f]",
    ),
    "message-is-not-given-back": (TREE("the_tree"), ST, "[(assv n (state-befores s)) => cdr]", "[#f 0]"),
    "move-from-an-end-that-is-gone": (TREE("the_tree"), S, "[(not (eqv? from (state:end-of now)))", "[#f"),
    "copy-has-the-other-branches": (
        TREE("the_tree"),
        ST,
        "(or (hashtable-ref path n #f)\n",
        "(or (member type tree-types) (hashtable-ref path n #f)\n",
    ),
    "copy-waits-for-the-original": (
        KILL,
        ST,
        "(closed s) [background '()] [questions '()]",
        "(closed s) [questions '()]",
    ),
    "spent-goes-back-too": (TREE("the_tree"), ST, "[branch b] [moving #f]", "[branch b] [spent 0] [moving #f]"),
    "files-are-not-spoken-of": (
        TREE("what_follows_no_branch"),
        ST,
        "(and changed? (string-append",
        "(and #f changed? (string-append",
    ),
    "news-of-a-left-branch-lost": (
        TREE("what_follows_no_branch"),
        ST,
        "(not (assv (message-n m) (state-befores s)))",
        "#f",
    ),
    "news-lost-where-it-began": (TREE("what_follows_no_branch"), ST, "[inbox (waiting s b)]", ""),
    "news-told-twice": (KILL, ST, "(not (memv (message-n m) (branch-taken b)))\n", "#t\n"),
    "room-keeps-nothing": (
        TREE("room_by_itself"),
        C,
        '(sessions:save-summary! s (%summary text "") from spent)',
        '(sessions:save-summary! s (%summary text "") #f spent)',
    ),
    "room-only-when-asked": (TREE("room_by_itself"), C, "(advice-add! sessions:next-step %when-full)", ""),
    "wish-for-room-forgotten": (
        TREE("room_when_asked"),
        ST,
        "[else (unless-room-is-wanted '(rest))]",
        "[else '(rest)]",
    ),
    "runs-before-the-yes": (TREE("the_user_is_asked"), S, "(or (not q) (state:question-answer q))", "#t"),
    "asked-again-after-a-start": (
        TREE("the_user_is_asked"),
        T,
        '(format "~a asks ~a: ~a" (call-id call) place text)',
        '(format "~a asks ~a: ~a ~a" (call-id call) place text (current-time))',
    ),
    "yes-for-every-call": (
        TREE("the_user_is_asked"),
        T,
        '(format "~a asks ~a: ~a" (call-id call) place text)',
        '(format "~a: ~a" place text)',
    ),
    "waiting-counts-as-a-crash": (TREE("the_user_is_asked"), S, "(state:asks-only? s)", "#f"),
    "asking-is-held-against-the-plugin": (
        TREE("the_user_is_asked"),
        T,
        "(%as '(tools) call\n         (lambda ()\n           (sessions:ask!",
        "((lambda (owner call run) (run)) '(tools) call\n         (lambda ()\n           (sessions:ask!",
    ),
    "restarts-count-as-crashes": (TREE("many_restarts_are_no_crashes"), S, "(unless orderly?", "(unless #f"),
    "stop-takes-any-turn": (
        TREE("stop_names_its_turn"),
        S,
        "(or (eq? turn 'any) (eqv? turn (state:state-turn (state-of id))))",
        "#t",
    ),
    "stop-lost-at-the-very-end": (
        TREE("stop_at_the_very_end"),
        S,
        '(and (state:state-stopping? now) (string=? why "done"))',
        "#f",
    ),
    "restart-does-not-wait": (
        TREE("restart_waits_for_replies"),
        SV,
        "(models:finish! 60) (restart)",
        "(restart)",
    ),
    "report-without-what-was-said": (
        CASE("subagent_and_its_people"),
        SUB,
        '(if (string=? why "done")',
        '(if (string=? why "never")',
    ),
    "advice-blamed-on-tools": (
        CASE("bad_plugin"),
        T,
        "(lambda (call) (%as (car c) call",
        "(lambda (call) (%as '(tools) call",
    ),
    "advice-on-the-main-thread": (
        CASE("bad_plugin"),
        T,
        "(call-task-set! call (fork-task (lambda (restore) (%work! call restore))))",
        "(call-task-set! call (spawn-task (lambda (restore) (%work! call restore))))",
    ),
    "main-thread-not-freed": (CASE("main_thread_held"), SV, "(cancel-task (car held) 'freed)", "(void)"),
    "tried-again-after-it-ended-chai": (
        CASE("a_plugin_that_ends_chai"),
        T,
        "[(and (member key %noted) (not started?))",
        "[#f",
    ),
    "tools-the-same-for-all": (
        CASE("tools_of_some_sessions"),
        T,
        "(define (%allowed? name) (or (not (allowed))",
        "(define (%allowed? name) (or #t (not (allowed))",
    ),
    "child-gets-any-tool": (
        CASE("tools_of_some_sessions"),
        SUB,
        "[mine (filter (lambda (name) (member name mine)) (vector->list wanted))]",
        "[mine (vector->list wanted)]",
    ),
    "failed-guard-lets-through": (
        CASE("bad_plugin"),
        T,
        "(let ([o (restore (lambda () (%run-advised call)))])",
        "(let ([o (restore (lambda () (guard (c [(not (cancelled? c)) (report c) (%run-tool call)])"
        " (%run-advised call))))])",
    ),
    "background-stop-only-ends-the-wait": (
        CASE("background_command_is_stopped"),
        B,
        "(define (%stop call)\n",
        "(define (%stop call) (void))\n(define (%unused-stop call)\n",
    ),
    "long-session-read-on-main-thread": (
        ["long.py"],
        MEM,
        """(join-task
                        (fork-task
                          (lambda (restore)
                            (hold-raise (lambda () (%replay id state:empty-state (sessions/database:records id 0)))))))""",
        """(values 'returned (list (hold-raise (lambda () (%replay id state:empty-state (sessions/database:records id 0))))))""",
    ),
    "start-without-a-lock": (
        COMMANDS("two_start_at_once"),
        START,
        "(unless (= 0 (flock! (port-file-descriptor lock) 6))",
        "(unless #t",
    ),
    "started-with-all-of-its-starters-environment": (
        COMMANDS("started_in_the_background"),
        START,
        " [environment given]",
        "",
    ),
    "started-in-its-starters-session": (
        COMMANDS("started_in_the_background"),
        START,
        "[new-session #t]",
        "[new-session #f]",
    ),
    "newer-database-not-told-apart": (COMMANDS("the_saved_form"), DB, "[(> found form)", "[#f"),
    "records-read-unchecked": (COMMANDS("the_saved_form"), DB, "        (check-record! type body #t)\n", ""),
    "hello-past-the-main-thread": (
        SERVED("a_slow_chai_is_left"),
        SV,
        '[("hello") (%on-main (lambda () \'()))]',
        '[("hello") \'()]',
    ),
    "a-notice-counts-as-an-answer": (
        SERVED("a_slow_chai_is_left"),
        START,
        '(or (%contains? said "{\\"answer\\":") (loop said))',
        "#t",
    ),
    "ended-at-the-first-silence": (
        SERVED("a_frozen_chai_is_ended"),
        SERVICE,
        "(define %checks 5)",
        "(define %checks 1)",
    ),
    "silences-counted-across-answers": (
        SERVED("a_frozen_chai_is_ended"),
        SERVICE,
        "[(answers) (delete-file (%count-file))]",
        "[(answers) (void)]",
    ),
}
EXTRA = {}


def limit(test):
    """About three times what the test takes when nothing is broken, in seconds."""
    return 600 if test[0] in ("kill.py", "service.py") else 240 if "bad_plugin" in test else 90


def make(name):
    test, file, old, new = MUTANTS[name]
    root = "%s/%s" % (ROOT, name)
    shutil.rmtree(root, ignore_errors=True)
    os.makedirs(root)
    for d in ("kernel", "build"):
        os.symlink("%s/%s" % (REPO, d), "%s/%s" % (root, d))
    for d in ("plugins", "tests", "docs"):
        shutil.copytree("%s/%s" % (REPO, d), "%s/%s" % (root, d), ignore=shutil.ignore_patterns("__pycache__"))
    shutil.copy(REPO + "/init.example.ss", root)
    for f, a, b in [(file, old, new)] + ([EXTRA[name]] if name in EXTRA else []):
        path = "%s/plugins/%s" % (root, f)
        with open(path) as source:
            text = source.read()
        assert text.count(a) == 1, (name, a, text.count(a))
        with open(path, "w") as source:
            source.write(text.replace(a, b))
    return root, test


def end_programs(root):
    """Ends what a failed test of this break leaves running: each has its home under the break's folder."""
    for pid in filter(str.isdigit, os.listdir("/proc")):
        try:
            with open("/proc/%s/environ" % pid, "rb") as f:
                environment = f.read().split(b"\0")
        except OSError:
            continue
        if any(e.startswith(b"HOME=" + root.encode() + b"/") for e in environment):
            os.kill(int(pid), signal.SIGKILL)


bad = 0
store = os.environ.get("CHAI_STORE", ROOT + "/store")
for name in sys.argv[1:] or MUTANTS:
    root, test = make(name)
    env = dict(os.environ, CHAI_ROOT=root + "/t", CHAI_STORE=store)
    p = subprocess.Popen(
        [sys.executable, root + "/tests/" + test[0], *test[1:]],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        cwd=root,
    )
    try:
        said = p.communicate(timeout=limit(test))[0].strip() or "it said nothing"
        failures = [line for line in said.splitlines() if line.startswith("FAILED")]
        noticed = p.returncode != 0 and (failures or said.splitlines())[-1][:230]
    except subprocess.TimeoutExpired:
        p.kill()
        noticed = "did not come to rest in %d s" % limit(test)
    end_programs(root)
    p.wait()
    p.stdout.close()
    bad += not noticed
    print("%-46s %s" % (name, "noticed: " + noticed if noticed else "NOT NOTICED"), flush=True)
    shutil.rmtree(root, ignore_errors=True)
if not bad and "CHAI_ROOT" not in os.environ:
    shutil.rmtree(ROOT, ignore_errors=True)
sys.exit(bad)
