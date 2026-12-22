;;; What a plugin can change, hear of and have done.
(import (chezscheme) (test) (support) (scripted) (json) (ai) (chai engine) (chai plugin)
  (only (ai format) request-messages request-max-output) (only (chai engine system) pause! path-join)
  (only (chai engine core) engine-registry) (only (chai engine registry) registered-tools agent-tool-name))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script engine session) lines (add ...) body ...)
     (let ([script (make-script lines)])
       (call-with-test-engine (scripted-plugins script add ...)
         (lambda (engine session) body ...)))]))

(define (last-shown script) (shown (car (script-requests script))))
(define (last-reason engine s) (get (last-body engine s "turn-ended") "reason"))
(define echo (tool "echo" (lambda (call) (done (or (call-argument call "text") "nothing")))))
(define (notices engine s) (map (lambda (b) (get b "text")) (bodies engine s "notice")))

(test "a hook changes what is sent, and the words that were typed are kept"
  (with-script (script engine s) '()
    ((hook 'message "expand"
       (lambda (session content origin)
         (cond
           [(equal? content "/bad") (deny "There is no such command.")]
           [(equal? content "/go") "Go, and report."]
           [else #f]))))
    (say engine s "/go" "plain")
    (check-equal? '("Go, and report." (reply "ok Go, and report.") "plain") (last-shown script))
    (check-equal? '("/go" #f) (map (lambda (b) (get b "typed")) (bodies engine s "user-message")))
    (check-equal? "/go" (get (car (vector->list (get (session-tree engine s) "nodes"))) "text"))
    (check-equal? 'refused (call-refused (lambda () (send! engine s "/bad"))))))

(test "a hook changes a context's prompt, and a request"
  (with-script (script engine s) '()
    ((lambda () (register-prompt-section! "identity" (lambda (session) "You are.")))
     (hook 'context "adds" (lambda (session sections) (append sections '(("more" . "Really.")))))
     (hook 'request "limits" (lambda (session) '((tell . "It is late.") (max-output . 77)))))
    (say engine s "a")
    (check-equal? '("You are." "Really.") (sections-of (last-body engine s "context-opened")))
    (check-equal? '((told "It is late.") "a") (last-shown script))
    (check-equal? 77 (request-max-output (car (script-requests script))))))

(test "what runs is what a hook made of the arguments, before and after an answer"
  (with-script (script engine s) '(("go" ((call "echo" ("text" . "a"))) "end"))
    (echo
     (hook 'call-arguments "changes" (lambda (call) (list (cons "text" (string-append (call-argument call "text") "!")))))
     (hook 'call "asks" (lambda (call judged) (ask (format "Run ~a?" (call-argument call "text"))))))
    (send! engine s "go")
    (check-equal? 'waiting (wait engine s))
    (let ([request (vector-ref (get (session-state engine s) "requests") 0)])
      (check-equal? '("Run a!?" (("text" . "a!"))) (list (get request "text") (get request "arguments")))
      (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s (get request "id") 'allow '((scope . always))))))
      (answer! engine s (get request "id") 'allow))
    (wait engine s)
    (check-equal? '(("echo" "done" "a!")) (results engine s))))

(test "no, and stop: the call is not made, and what waits comes back"
  (with-script (script engine s) '(("go" ((call "echo")) "end"))
    (echo (hook 'call "asks" (lambda (call judged) (ask "?"))))
    (send! engine s "go")
    (wait engine s)
    (send! engine s "later")
    (answer! engine s (get (vector-ref (get (session-state engine s) "requests") 0) "id") 'stop)
    (check-equal? 'idle (wait engine s))
    (check-equal? '("cancelled" "cancelled") (list (car (outcomes engine s)) (last-reason engine s)))
    (check-equal? 1 (vector-length (get (last-body engine s "answer") "messages")))
    ;; A copy lacks the message that was given back.
    (let-values ([(fork messages) (fork-session! engine s)])
      (say engine fork "x")
      (check-equal? "ok x" (last-reply engine fork)))))

(test "a question can have several fields, and each has its answer"
  (define fields
    '(((name . "colour") (text . "Which?") (kind . choice) (choices "red" "blue"))
      ((name . "days") (text . "When?") (kind . choices) (choices "Mon" "Tue"))))
  (with-script (script engine s) '(("go" ((call "asks")) "end"))
    ((tool "asks" (lambda (call) (done (json->string (ask-user! call fields))))))
    (send! engine s "go")
    (wait engine s)
    (let ([id (get (vector-ref (get (session-state engine s) "requests") 0) "id")])
      (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s id '((colour . "red"))))))
      (answer! engine s id '((colour . "something else") (days "Mon" "Tue"))))
    (wait engine s)
    (check-equal? "{\"colour\":\"something else\",\"days\":[\"Mon\",\"Tue\"]}" (caddr (car (results engine s))))))

(define long (make-string 3000 #\a))
(test "a hook gives a summary itself, or refuses it"
  (for-each
    (lambda (said reason shown)
      (with-script (script engine s) `(("one" ,long) ("two" ,long) ("three" "third"))
        ((hook 'summary "own" (lambda (session kind text) (check-equal? 'compaction kind) said)))
        (say engine s "one" "two" "three")
        (forget-requests! script)
        (compact! engine s)
        (wait engine s)
        (check-equal? '() (script-requests script))
        (check-equal? reason (last-reason engine s))
        (say engine s "x")
        (check-equal? shown (car (last-shown script)))))
    (list "In short." (deny "Not now.")) '("done" "failed")
    '("Summary of the conversation so far:\nIn short." "one")))

(test "a hook gives the summary of a branch that is left"
  (with-script (script engine s) '() ((hook 'summary "own" (lambda (session kind text) (format "~a!" kind))))
    (say engine s "one" "two")
    (move! engine s (said-id engine s "two") '((summary . #t)))
    (wait engine s)
    (check-equal? "branch!" (get (last-body engine s "moved") "summary"))))

(test "a hook has a turn go on"
  (let ([left 2])
    (with-script (script engine s) '()
      ((hook 'turn-end "checks" (lambda (session) (and (> left 0) (begin (set! left (- left 1)) "Look again.")))))
      (say engine s "a")
      (check-equal? '("a" (reply "ok a") "Look again." (reply "ok Look again.") "Look again.") (last-shown script))
      (check-equal? 1 (count-of "turn-ended" engine s))
      (check-equal? "plugin" (get (last-body engine s "user-message") "origin" "kind")))))

(test "a hook has a failed request tried again, on another model for the rest of the turn"
  (with-script (script engine s) '(("go" ((tries ((fail quota "no money" #f)) ((call "echo")))) "end"))
    (echo
     (hook 'retry "pool"
       (lambda (session failure tries)
         (and (equal? (get failure "kind") "quota") (= tries 0) '((wait . 1) (settings (model . "m2")))))))
    (say engine s "go" "next")
    (check-equal? '("m1" "m2" "m2" "m1") (map (lambda (b) (get b "model")) (bodies engine s "model-started")))))

(test "a hook that goes wrong where there is nothing to refuse is told of and passed over"
  (with-script (script engine s) '()
    ((hook 'turn-end "bad" (lambda (session) (car 1))) (hook 'turn-end "slow" (lambda (session) (let loop () (loop))) 0.1))
    (say engine s "a")
    (check-equal? "done" (last-reason engine s))
    (check-equal? 2 (length (notices engine s)))
    (check (contains? (car (notices engine s)) "\"bad\" raised"))
    (check (contains? (cadr (notices engine s)) "longer than 0.1 s"))))

(test "a tool can end the turn with its result"
  (with-script (script engine s) '(("go" ((call "last")) "never"))
    ((tool "last" (lambda (call) (ending-turn (done "x")))))
    (say engine s "go")
    (check-equal? '("done" 1) (list (last-reason engine s) (count-of "message" engine s)))
    (say engine s "next")
    (check-equal? '("go" (reply "" "last") (result "x" #f) "next") (last-shown script))))

(test "tools that may not run beside others run alone"
  (let ([inside 0] [beside? #f] [mutex (make-mutex)])
    (define (run name traits)
      (lambda ()
        (register-tool!
          (make-agent-tool name "" '()
            (lambda (call)
              (with-mutex mutex (set! inside (+ inside 1)))
              (pause! 20)
              (when (string=? name "alone") (set! beside? (or beside? (> inside 1))))
              (with-mutex mutex (set! inside (- inside 1)))
              (done "x"))
            #f #f traits))))
    (with-script (script engine s) '(("go" ((call "with") (call "alone") (call "with") (call "alone")) "end"))
      ((run "with" '()) (run "alone" '(alone)))
      (say engine s "go")
      (check-equal? '(#f 4) (list beside? (length (results engine s)))))))

(test "listeners hear what happened, in order, and of the beginning and the end"
  (let ([heard '()] [folder (new-folder)])
    (define (hears . events)
      (map (lambda (event)
             (listener event "all"
               (lambda (session body) (set! heard (cons (cons event (and session (session-id session))) heard)))))
           events))
    (call-with-engine folder
      (apply scripted-plugins (make-script '(("go" ((call "echo")) "end"))) echo
        (hears 'started 'closing 'session-created 'session-archived 'session-deleted 'settings-changed 'turn-begun 'turn-ended
          'call-ended 'moved 'forked))
      (lambda (engine)
        (create-session! engine folder '() "s")
        (say engine "s" "go")
        (move! engine "s" (said-id engine "s" "go"))
        (fork-session! engine "s" #f "f")
        (change-settings! engine "s" '((archived . #t)))
        (delete-session! engine "s")))
    (check-equal?
      '((started . #f) (session-created . "s") (settings-changed . "s") (turn-begun . "s") (call-ended . "s") (turn-ended . "s")
        (moved . "s") (forked . "f") (settings-changed . "s") (session-archived . "s") (session-deleted . "s") (closing . #f))
      (reverse heard))
    (remove-folder folder)))

(test "what is registered can be withdrawn, and then what it replaced counts again"
  (let ([withdraw #f])
    (with-script (script engine s) '(("a" ((call "x")) "end") ("b" ((call "x")) "end"))
      ((tool "x" (lambda (call) (done "old")))
       (hook 'request "replaces"
         (lambda (session)
           (unless withdraw (set! withdraw (register-tool! (make-agent-tool "x" "" '() (lambda (call) (done "new"))))))
           #f)))
      (say engine s "a")
      (withdraw)
      (say engine s "b")
      (check-equal? '("new" "old") (map caddr (results engine s))))))

(test "a plugin keeps data for a branch, a session and all, and reads what there is"
  (let ([seen #f])
    (define (look call)
      (define session (call-session call))
      (let ([before (list (branch-data session "n") (session-data session "n") (shared-data "n"))])
        (save-branch-data! session "n" 1)
        (save-session-data! session "n" 2)
        (save-session-data! session "m" 3)
        (save-shared-data! "n" '(("x" . 4)))
        (set! seen
          (list before (list (branch-data session "n") (session-data session "n") (session-data session "m") (shared-data "n"))
            (session-setting session 'model) (get (session-status session) "activity")
            (length (session-records session 2)) (get (car (session-records session)) "type")))
        (done "x")))
    (with-script (script engine s) '(("go" ((call "look")) "end")) ((tool "look" look))
      (say engine s "go")
      (check-equal? '((#f #f #f) (1 2 3 (("x" . 4))) "m1" "working" 2 "created") seen)
      (move! engine s (said-id engine s "go"))
      (say engine s "go")
      (check-equal? '(#f 2 (("x" . 4))) (car seen)))))

(test "a plugin asks a model on its own, tells the user, and starts a session"
  (let ([other #f] [title #f])
    (define (act call)
      (define session (call-session call))
      (set! title (reply-text (ask-model session "title" "Name it." (list (user-message "name")) '((model . "small")))))
      (show-notice! session "Look." 'warning)
      (set! other (start-session! (session-folder session) '((name . "Other"))))
      (send-message! other "hello" '((label . "from act") (settings (model . "own"))))
      (let-values ([(reason why) (wait-for-session other)]) (done (format "~a ~a" reason (session-last-reply other)))))
    (with-script (script engine s) '(("go" ((call "act")) "end")) ((tool "act" act))
      (say engine s "go")
      (check-equal? "ok name" title)
      (check-equal? '(("act" "done" "done ok hello")) (results engine s))
      (check-equal? '("Look.") (notices engine s))
      (check-equal? '("m1" "small") (sort string<? (map (lambda (e) (get e "model")) (vector->list (get (session-state engine s) "spent")))))
      (check-equal? '("Other" "own" "from act")
        (list (get (session-state engine (session-id other)) "settings" "name")
          (get (last-body engine (session-id other) "model-started") "model")
          (get (last-body engine (session-id other) "user-message") "label"))))))

(test "a plugin changes its session's settings, and keeps Chai running"
  (let ([release #f] [folder (new-folder)])
    (define path (path-join folder "socket"))
    (call-with-engine folder
      (scripted-plugins (make-script '(("go" ((call "act")) "end")))
        (tool "act"
          (lambda (call)
            (change-session-settings! (call-session call) '((name . "Mine")))
            (set! release (keep-running!))
            (done "x"))))
      (lambda (engine)
        (define why #f)
        (create-session! engine folder '() "s")
        (say engine "s" "go")
        (check-equal? "Mine" (get (session-state engine "s") "settings" "name"))
        (fork-thread (lambda () (set! why (serve-engine! engine path 100))))
        (pause! 1500)
        (check-equal? #f why)
        (release)
        (eventually "it ends" (lambda () why))
        (check-equal? 'idle why)))
    (remove-folder folder)))

(test "a message can wait for a turn that something else begins, and a plugin's is not taken for the user's"
  (with-script (script engine s) '()
    ((hook 'request "adds"
       (lambda (session) (unless (branch-data session "sent") (save-branch-data! session "sent" #t) (send-message! session "aside" '((waits . #t)))) #f)))
    (say engine s "a" "b")
    (check-equal? '("a" "aside") (filter string? (list-head (last-shown script) 2)))
    (check-equal? 2 (count-of "turn-ended" engine s))))
