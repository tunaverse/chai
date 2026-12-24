;;; What a plugin registers is its own: it fails alone, can be turned off, and
;;; takes nobody's name.
(import (chezscheme) (test) (support) (scripted) (chai engine) (chai plugin) (only (chai engine system) path-join ensure-folder! pause!)
  (only (chai engine errors) condition-text) (only (chai engine rpc) own-methods) (only (chai engine core) engine-registry held-open? registry-at)
  (only (chai engine registry) call-with-registry run-plugin! plugin-patience registered-plugins plugin-name plugin-state plugin-problem find-agent find-tool registered-hooks))

(define (put! path text)
  (ensure-folder! (path-parent path))
  (call-with-output-file path (lambda (out) (display text out)) 'truncate))

(define (says name text) (format "(register-tool! (make-agent-tool ~s \"\" '() (lambda (call) (done ~s))))\n" name text))

;; FILES are (NAME TEXT ...) each, of which init.ss is run. BEFORE does what
;; comes with Chai.
(define (call-with-files lines before files procedure)
  (let ([folder (new-folder)] [script (make-script lines)])
    (for-each (lambda (f) (put! (path-join folder (car f)) (apply string-append (cdr f)))) files)
    (dynamic-wind
      void
      (lambda ()
        (call-with-engine folder
          (scripted-plugins script before
            (lambda () (parameterize ([source-directories (list folder)]) (load-code "init.ss"))))
          (lambda (engine) (procedure engine (create-session! engine (work-folder-of folder) '() "s") script))))
      (lambda () (remove-folder folder)))))
(define-syntax with-files
  (syntax-rules ()
    [(_ (engine s script) lines before files body ...)
     (call-with-files lines before files (lambda (engine s script) body ...))]))
;; Why the engine does not open.
(define (refusal before files)
  (guard (c [#t (condition-text c)]) (with-files (engine s script) '() before files "it opened")))

(define (plugins engine)
  (map (lambda (p) (list (plugin-name p) (plugin-state p))) (registered-plugins (engine-registry engine))))
(define (left-out engine s) (map (lambda (p) (list (get p "name") (get p "problem"))) (vector->list (or (get (session-state engine s) "failed-plugins") '#()))))

(test "a plugin that fails is left out whole, with its name in every session, and the others go on"
  (with-files (engine s script) '(("go" ((call "one") (call "two") (call "three")) "end")) void
    `(("init.ss" "(load-plugin \"one.ss\") (load-plugin \"three/plugin.ss\") (load-plugin \"two.ss\")" ,(says "own" "x"))
      ("one.ss" ,(says "one" "1")) ("two.ss" ,(says "two" "2"))
      ("three/plugin.ss" ,(says "three" "3")
        "(register-prompt-section! \"three\" (lambda (session) \"Three.\"))
         (register-hook! 'call \"all\" (lambda (call judged) (deny \"no\")))
         (set-default-settings! '((effort . high) (steps . 1)))
         (keep-running!)
         (car 1)"))
    (say engine s "go")
    (check-equal? '("done" "done" "not-run") (sort string<? (outcomes engine s)))
    (check-equal? "end" (last-reply engine s))
    (check-equal? '() (sections-of (last-body engine s "context-opened")))
    (check-equal? #f (get (last-body engine s "model-started") "effort"))
    (check-equal? #f (held-open? engine))
    (check-equal? '(("one" on) ("three" failed) ("two" on)) (plugins engine))
    (check-equal? '(("three" "car: 1 is not a pair")) (left-out engine s))))

(test "what a plugin that failed has loaded goes with it"
  (with-files (engine s script) '() void
    `(("init.ss" "(load-plugin \"outer.ss\")") ("inner.ss" ,(says "inner" "x")) ("outer.ss" "(load-plugin \"inner.ss\") (error 'outer \"it broke\")"))
    (check-equal? '(("outer" failed) ("inner" off)) (plugins engine))
    (check-equal? #f (find-tool (engine-registry engine) "inner"))))

(test "a thread that a failed plugin left can register nothing"
  (with-files (engine s script) '() void
    `(("init.ss" "(load-plugin \"leaves.ss\")")
      ("leaves.ss" "(define folder (current-directory))
         (fork-thread
           (lambda ()
             (sleep (make-time 'time-duration 100000000 0))
             (guard (c [#t (void)]) " ,(says "late" "x") ")))
         (error 'leaves \"it broke\")"))
    (pause! 300)
    (check-equal? #f (find-tool (engine-registry engine) "late"))))

(test "a plugin that is required has init.ss fail with it"
  (let ([files '(("init.ss" "(load-plugin \"guard.ss\" [required])") ("guard.ss" "(car 1)"))])
    (check-equal? "the plugin \"guard\", which is required, did not load: car: 1 is not a pair" (refusal void files))))

(test "two plugins cannot have one name for a thing, and the later one fails; one plugin can give a name again"
  (define (rules) (run-plugin! "rules" #f #t (lambda () (register-hook! 'call "rules" (lambda (call judged) (deny "Denied."))))))
  (define allows "(register-hook! 'call \"rules\" (lambda (call judged) allow))")
  (check-equal? "register-hook!: there is already a hook of call named \"rules\", of the plugin \"rules\"" (refusal rules `(("init.ss" ,allows))))
  (with-files (engine s script) '(("go" ((call "one")) "end")) rules
    `(("init.ss" "(load-plugin \"one.ss\") (load-plugin \"bad.ss\") (load-plugin \"more/one.ss\")" "(load-plugin \"again.ss\")")
      ("one.ss" ,(says "one" "1")) ("more/one.ss" "(car 1)") ("bad.ss" ,(says "two" "2") ,allows)
      ("again.ss" "(define old " ,(says "x" "old") ") (define new " ,(says "x" "new") ") (old)"))
    (say engine s "go")
    (check-equal? '("denied") (outcomes engine s))
    (check-equal? '(("rules" on) ("one" on) ("bad" failed) ("one" failed) ("again" on)) (plugins engine))
    (check (contains? (cadr (assoc "one" (left-out engine s))) "already a plugin named \"one\""))
    (check-equal? #f (find-tool (engine-registry engine) "two"))
    (check (find-tool (engine-registry engine) "x"))))

(test "init.ss turns a plugin off, and can put another of its name in its place; a plugin cannot"
  (define (own) (run-plugin! "search" #f #f (lambda () (register-tool! (make-agent-tool "find" "" '() (lambda (call) (done "old")))))))
  (with-files (engine s script) '(("go" ((call "find")) "end")) own
    `(("init.ss" "(without-plugin \"search\") (load-plugin \"search.ss\")") ("search.ss" ,(says "find" "new")))
    (say engine s "go")
    (check-equal? '(("find" "done" "new")) (results engine s))
    (check-equal? '(("search" on)) (plugins engine)))
  (with-files (engine s script) '(("go" ((call "find")) "end")) own
    '(("init.ss" "(load \"off.ss\") (load-plugin \"sly.ss\")") ("off.ss" "(without-plugin \"search\")") ("sly.ss" "(without-plugin \"search\")"))
    (say engine s "go")
    (check-equal? '("not-run") (outcomes engine s))
    (check-equal? '(("search" off) ("sly" failed)) (plugins engine))
    (check (contains? (cadr (car (left-out engine s))) "only init.ss")))
  (check (contains? (refusal own '(("init.ss" "(without-plugin \"serach\")"))) "there is no plugin named \"serach\"")))

(test "while a plugin has failed, what only it had is missed by those that use it, but a mode by all"
  (define files
    `(("init.ss" "(load-plugin \"vendor.ss\") (define-agent \"far\" [distance 3]) (set-default-settings! '((provider . \"vendor\") (distance . 2)))")
      ("vendor.ss" "(car 1) (register-setting! 'distance '(session agent) number?)")))
  (with-files (engine s script) '() void files
    (say engine s "x")
    (check-equal? "there is no provider named \"vendor\"" (get (last-body engine s "turn-ended") "message"))
    (change-settings! engine s '((provider . "scripted")))
    (say engine s "y")
    (check-equal? "ok y" (last-reply engine s))
    (check (contains? (get (find-agent (engine-registry engine) "far") "problem") "distance")))
  (check (contains? (refusal void '(("init.ss" "(load-plugin \"modes.ss\") (set-default-settings! '((mode . \"strict\")))") ("modes.ss" "(car 1)")))
           "there is no mode named \"strict\""))
  ;; Of a plugin that is there, its own wrong settings are its own fault.
  (with-files (engine s script) '() void
    '(("init.ss" "(load-plugin \"wrong.ss\")") ("wrong.ss" "(set-default-settings! '((steps . 0)))"))
    (check (contains? (cadr (car (left-out engine s))) "0 is not a value for steps"))
    (say engine s "x")
    (check-equal? "ok x" (last-reply engine s))))

(test "the rules of a plugin's settings stand beside the user's, and neither replaces the other"
  (define rules-seen '())
  (define (look) (register-listener! 'turn-ended "looks" (lambda (session body) (set! rules-seen (map (lambda (r) (list (car r) (cadr r) (length (cdddr r)))) (session-rules session))))))
  (with-files (engine s script) '() look
    '(("init.ss" "(set-default-settings! '((rules (edit deny)))) (load-plugin \"box.ss\")") ("box.ss" "(set-default-settings! '((rules (edit allow) (bash ask))))"))
    (say engine s "x")
    (eventually "it heard" (lambda () (pair? rules-seen)))
    (check-equal? '((user "your settings" 1) (source "the plugin \"box\"" 2)) rules-seen)))

(define (project . add)
  (lambda ()
    (register-source! "project"
      (let ([made #f])
        (lambda (folder)
          (unless made (set! made (map (lambda (add) (registrations "project" folder add)) add)))
          made)))))

(test "what init.ss sets counts before what its plugins set, whichever comes first, and a project's before both"
  (define plugin '("open.ss" "(set-default-settings! '((mode . \"allow\") (steps . 3) (effort . high)))"))
  (define own "(register-mode! \"ask\" '((rules (change ask)))) (register-mode! \"allow\" '((rules))) (set-default-settings! '((mode . \"ask\") (effort . low)))")
  (define (now engine s) (map (lambda (name) (get (session-state engine s) "settings" name)) '("mode" "effort" "steps")))
  (for-each
    (lambda (init)
      (with-files (engine s script) '() void `(("init.ss" ,@init) ,plugin)
        (check-equal? '("ask" "low" 3) (now engine s))
        (say engine s "x")
        (check-equal? '("ask" "low" 3) (now engine s))))
    (list (list own "(load-plugin \"open.ss\")") (list "(load-plugin \"open.ss\")" own)))
  (with-files (engine s script) '()
    (project
      (lambda ()
        (set-default-settings! '((effort . medium)))
        (run-plugin! "its" "its.ss" #f (lambda () (set-default-settings! '((effort . high) (steps . 9)))))))
    `(("init.ss" ,own "(load-plugin \"open.ss\")") ,plugin)
    (check-equal? '("ask" "medium" 9) (now engine s))))

(test "a plugin that does not come to an end is left out by name, and the others go on"
  (parameterize ([plugin-patience 300])
    (with-files (engine s script) '(("go" ((call "two") (call "one")) "end")) void
      `(("init.ss" "(load-plugin \"one.ss\") (load-plugin \"two.ss\")") ("one.ss" ,(says "one" "1") "(let loop () (loop))") ("two.ss" ,(says "two" "2")))
      (say engine s "go")
      (check-equal? '(("one" "it did not load within 0.3 s")) (left-out engine s))
      (check-equal? '("done" "not-run") (sort string<? (outcomes engine s))))))

(test "a plugin's method cannot have the name of one of Chai's own, which are those that the server answers"
  (define answered
    (let find ([form (call-with-input-file "src/chai/engine/server.sls" read)])
      (cond
        [(not (pair? form)) '()]
        [(and (eq? (car form) 'case) (pair? (cdr form)) (eq? (cadr form) 'method))
         (apply append (map (lambda (clause) (if (pair? (car clause)) (car clause) '())) (cddr form)))]
        [else (append (find (car form)) (find (cdr form)))])))
  (check-equal? (sort string<? answered) (sort string<? own-methods))
  (with-files (engine s script) '() void
    `(("init.ss" "(load-plugin \"states.ss\")") ("states.ss" "(register-method! \"state\" (lambda (params) 1))"))
    (check-equal? '(("states" "register-method!: \"state\" is a method of Chai itself")) (left-out engine s))))

;; A plugin has the agent "theirs", with the rules and in the mode given, as
;; every session's.
(define (with-their-agent mode rules lines procedure)
  (define (modes)
    (run-plugin! "modes" #f #f
      (lambda ()
        (register-mode! "allow" '((rules)))
        (register-mode! "ask" '((rules (change ask))))
        (register-mode! "never" '((rules (change deny)) (without-tools "bash")))
        (register-mode! "but" '((rules (change deny) (edit "notes" ask))))
        (register-mode! "leaves" '((rules (change deny) (edit "notes" allow))))
        (set-default-settings! '((mode . "allow"))))))
  (with-files (engine s script) '() modes
    `(("init.ss" "(load-plugin \"agent.ss\")" ,lines)
      ("agent.ss" ,(format "(register-agent! \"theirs\" '((mode . ~s) (rules . ~s))) (set-default-settings! '((agent . \"theirs\")))" mode rules)))
    (procedure engine s)))
(define (mode-of engine s) (get (session-state engine s) "settings" "mode"))
(define (effects engine s) (map (lambda (r) (get r "effect")) (vector->list (or (get (session-agent (view engine s)) "rules") '#()))))

(test "the agent that a plugin has for every session does not loosen the mode that init.ss sets"
  (for-each
    (lambda (users theirs expected)
      (with-their-agent theirs '((bash "ls" allow) (bash "rm *" deny)) (format "(set-default-settings! '((mode . ~s)))" users)
        (lambda (engine s)
          (define (check-now)
            (check-equal? (list users theirs expected) (list users theirs (mode-of engine s)))
            (check-equal? (if (string=? users "allow") '("allow" "deny") '("deny")) (effects engine s)))
          (check-now)
          (say engine s "x")
          (check-now)
          (check-equal? "theirs" (get (session-state engine s) "agent")))))
    '("ask" "ask" "never" "never" "ask" "ask" "but" "allow" "never") '("allow" "never" "ask" "never" "leaves" "but" "but" "ask" "but")
    '("ask" "never" "never" "never" "ask" "but" "but" "ask" "never")))

(test "an agent that the user chose, and one that he has no mode against, bring theirs"
  (define rules '((bash "ls" allow)))
  (define (check-allowed engine s) (check-equal? '("allow" ("allow")) (list (mode-of engine s) (effects engine s))))
  (with-their-agent "allow" rules "(set-default-settings! '((agent . \"theirs\") (mode . \"ask\")))" check-allowed)
  (with-their-agent "allow" rules "(set-default-settings! '((mode . \"ask\")))"
    (lambda (engine s)
      (check-equal? "ask" (mode-of engine s))
      (change-settings! engine s '((agent . "theirs")))
      (check-allowed engine s)))
  (with-their-agent "ask" rules "" (lambda (engine s) (check-equal? '("ask" ("allow")) (list (mode-of engine s) (effects engine s))))))

(test "while the plugin of a tool has failed, what that tool began is left, and gone on with once it loads"
  (let ([folder (new-folder)] [script (make-script '(("go" ((call "act" ("in" . "back")) (call "act")) "end") ("other" "fine")))])
    (define file (path-join folder "act.ss"))
    ;; Its work ends once the file that it waits for is there.
    (define good
      (format
        "(define (run call) (let loop () (cond [(file-exists? ~s) (done \"built\")] [(call-cancelled? call) (failed \"x\")] [else (sleep (make-time 'time-duration 5000000 0)) (loop)])))
         (register-tool! (make-agent-tool \"act\" \"\" '()
           (lambda (call)
             (let loop () (when (call-argument call \"not-yet\") (call-cancelled? call) (sleep (make-time 'time-duration 5000000 0)) (loop)))
             (intend! call 1) (when (call-argument call \"in\") (call-background! call)) (run call))
           (lambda (call data) (run call))))"
        (path-join folder "end")))
    (define (open procedure)
      (call-with-engine folder
        (scripted-plugins script (lambda () (parameterize ([source-directories (list folder)]) (load-plugin "act.ss"))))
        procedure)
      (wait-for-folder folder))
    (define (ends engine) (list (outcomes engine "s") (map (lambda (b) (get b "outcome")) (bodies engine "s" "work-ended"))))
    (define (goes-on engine s) (vector-length (get (session-state engine s) "work")))
    (define (look engine)
      (check-equal? 'waiting (wait engine "s"))
      (check (contains? (get (session-state engine "s") "reason") "a call of act is left as it is"))
      (check-equal? '(("running") ()) (ends engine))
      (check-equal? '(1 2 1) (list (goes-on engine "s") (goes-on engine "t") (goes-on engine "u")))
      (check-equal? 1 (count-of "notice" engine "s"))
      (check (contains? (get (last-body engine "s" "notice") "text") "act-1 is left as it is: there is no tool named act")))
    (put! file good)
    (open
      (lambda (engine)
        (for-each (lambda (s) (create-session! engine (work-folder-of folder) '() s)) '("s" "t" "u"))
        (send! engine "s" "go")
        (for-each (lambda (s) (start-work! (view engine s) "act" '() '((origin . user)))) '("t" "t"))
        (start-work! (view engine "u") "act" '(("not-yet" . #t)) '((origin . user)))
        (eventually "all has begun"
          (lambda () (equal? '(2 2 0) (list (count-of "tool-started" engine "s") (count-of "work-started" engine "t") (count-of "work-started" engine "u")))))))
    (put! file "(car 1)")
    (open look)
    (open
      (lambda (engine)
        (look engine)
        (say engine "t" "other")
        (check-equal? "fine" (last-reply engine "t"))
        ;; Nothing could tell the tool.
        (check (contains? (guard (c [#t (condition-text c)]) (end-work! engine "t") "it ended") "act-1, act-2 cannot be ended"))
        (check-equal? 'working (call-refused (lambda () (delete-session! engine "t"))))
        ;; What has not begun needs no tool to end.
        (end-work! engine "u")
        (check-equal? '(0 "cancelled") (list (goes-on engine "u") (get (last-body engine "u" "work-ended") "outcome")))))
    (put! file good)
    (put! (path-join folder "end") "")
    (open
      (lambda (engine)
        (check-equal? 'idle (wait engine "s"))
        (eventually "the work ends" (lambda () (for-all (lambda (s) (= 0 (goes-on engine s))) '("s" "t" "u"))))
        (check-equal? 'idle (wait engine "s"))
        (check-equal? '(("running" "done") ("done")) (ends engine))
        (check-equal? "done" (get (last-body engine "s" "turn-ended") "reason"))))
    (remove-folder folder)))

(test "a call that is left can be cancelled, and without a failed plugin it is not known what became of it"
  (define good "(register-tool! (make-agent-tool \"act\" \"\" '() (lambda (call) (intend! call 1) (let loop () (if (call-cancelled? call) (failed \"x\") (begin (sleep (make-time 'time-duration 5000000 0)) (loop))))) (lambda (call data) (unknown \"?\"))))")
  (for-each
    (lambda (init look)
      (let ([folder (new-folder)] [script (make-script '(("go" ((call "act")) "end")))])
        (define (open procedure)
          (call-with-engine folder (scripted-plugins script (lambda () (parameterize ([source-directories (list folder)]) (load-code "init.ss")))) procedure)
          (wait-for-folder folder))
        (put! (path-join folder "init.ss") "(load-plugin \"act.ss\")")
        (put! (path-join folder "act.ss") good)
        (open
          (lambda (engine)
            (create-session! engine (work-folder-of folder) '() "s")
            (send! engine "s" "go")
            (eventually "it has begun" (lambda () (pair? (bodies engine "s" "tool-started"))))))
        (put! (path-join folder "init.ss") init)
        (put! (path-join folder "act.ss") "(car 1)")
        (open look)
        (remove-folder folder)))
    '("(load-plugin \"act.ss\")" "(load-plugin \"act.ss\") (without-plugin \"act\")")
    (list
      (lambda (engine)
        (check-equal? 'waiting (wait engine "s"))
        (cancel-turn! engine "s")
        (check-equal? 'idle (wait engine "s"))
        (check-equal? '("cancelled") (outcomes engine "s")))
      (lambda (engine)
        (check-equal? 'waiting (wait engine "s"))
        (check-equal? '("unknown") (outcomes engine "s"))))))

(test "a project takes no name of the user's plugins, but for an agent, which counts there"
  (define (its-own)
    (register-agent! "a" '((text . "Of here.")))
    (register-hook! 'request "tells" (lambda (session) "Inner.")))
  (define (outer) (register-hook! 'request "tells" (lambda (session) "Outer.")))
  (with-files (engine s script) '() (project its-own outer)
    '(("init.ss" "(define-agent \"a\" [text \"Of the user.\"]) (register-hook! 'request \"tells\" (lambda (session) \"User.\"))"))
    (check-equal? "Of here." (get (find-agent (registry-at engine "/") "a") "text"))
    (check-equal? 3 (length (registered-hooks (registry-at engine "/") 'request)))
    (say engine s "x")
    (check-equal? '((told "User.") (told "Outer.") (told "Inner.")) (list-head (shown (car (script-requests script))) 3)))
  (for-each
    (lambda (add why)
      (with-files (engine s script) '() void `(("init.ss" ,(says "x" "x")))
        (check (contains? (guard (c [#t (condition-text c)]) (call-with-registry (engine-registry engine) (lambda () (registrations "project" "/" add))) "it did") why))))
    (list (lambda () (register-tool! (make-agent-tool "x" "" '() (lambda (call) (done "y"))))) (lambda () (run-plugin! "broken" "broken.ss" #f (lambda () (car 1)))))
    '("there is already a tool named \"x\", of init.ss" "the plugin \"broken\", which is required")))
