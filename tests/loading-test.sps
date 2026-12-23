;;; What a plugin registers is its own: it fails alone, can be turned off, and
;;; takes nobody's name.
(import (chezscheme) (test) (support) (scripted) (chai engine) (chai plugin) (only (chai engine system) path-join ensure-folder! pause!)
  (only (chai engine errors) condition-text) (only (chai engine core) engine-registry held-open? registry-at)
  (only (chai engine registry) call-with-registry run-plugin! registered-plugins plugin-name plugin-state plugin-problem find-agent find-tool registered-hooks))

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
