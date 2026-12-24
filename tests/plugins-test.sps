;;; What a plugin can change, hear of and have done.
(import (chezscheme) (test) (support) (scripted) (json) (ai) (chai engine) (chai plugin)
  (only (ai format) request-messages request-max-output) (only (chai engine system) pause! path-join)
  (only (chai engine core) engine-registry) (only (chai engine registry) registered-tools agent-tool-name run-plugin!))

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

(test "a hook that gives nothing for a result leaves it, and one that goes wrong withholds it"
  (for-each
    (lambda (heard expected)
      (with-script (script engine s) '(("go" ((call "echo" ("text" . "a"))) "end")) (echo (hook 'result "sees" heard))
        (say engine s "go")
        (check-equal? expected (caddr (car (results engine s))))))
    (list (lambda (call outcome) #f) (lambda (call outcome) 5) (lambda (call outcome) (error 'hear "it broke")))
    '("a" "[The output is withheld: the hook \"sees\" gave 5]" "[The output is withheld: the hook \"sees\" raised: hear: it broke]")))

(test "a hook that leaves a call no arguments does so"
  (with-script (script engine s) '(("go" ((call "says" ("text" . "a"))) "end"))
    ((tool "says" (lambda (call) (done (if (call-argument call "text") "some" "none")))) (hook 'call-arguments "empties" (lambda (call) '())))
    (say engine s "go")
    (check-equal? "none" (caddr (car (results engine s))))))

(test "what was typed is kept, with an image too, when a hook changes the message"
  (with-script (script engine s) '()
    ((hook 'message "expands" (lambda (session content origin) (if (pair? content) (cons (make-text "All of it. ") (cdr content)) #f))))
    (send! engine s (list (make-text "/look ") (make-image "image/png" (tiny-png 7)) (make-text "here")))
    (wait engine s)
    (let ([message (last-body engine s "user-message")])
      (check-equal? "/look here" (get message "typed"))
      (check-equal? "All of it. " (get (vector-ref (get message "parts") 0) "text")))
    (send! engine s (list (make-image "image/png" (tiny-png 7)) (make-text "")))
    (wait engine s)
    (check-equal? #f (get (last-body engine s "user-message") "typed"))))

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
(define (get-symbol alist name) (cdr (assq name alist)))
(define (last-id asked) (get-symbol (car (reverse (get-symbol asked 'items))) 'id))
(test "a hook gives a summary itself, or refuses it"
  (for-each
    (lambda (said reason shown)
      (with-script (script engine s) `(("one" ,long) ("two" ,long) ("three" "third"))
        ((hook 'summary "own"
           (lambda (session asked)
             (check-equal? 'compaction (get-symbol asked 'why))
             (if (string? said) (list (cons 'kept (last-id asked)) (cons 'text said)) said))))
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
  (with-script (script engine s) '() ((hook 'summary "own" (lambda (session asked) `((text . ,(format "~a!" (get-symbol asked 'why)))))))
    (say engine s "one" "two")
    (move! engine s (said-id engine s "two") '((summary . #t)))
    (wait engine s)
    (check-equal? "branch!" (get (last-body engine s "moved") "summary"))))

(test "a hook of summaries gets what is to be summarised, and says what to ask and what to keep"
  (let ([got '()])
    (with-script (script engine s) `(("one" ,long) ("two" ,long) ("three" "third"))
      ((hook 'summary "own"
         (lambda (session asked)
           (set! got (cons asked got))
           (list (cons 'kept (last-id asked)) (list 'ask "You summarise." "What was it?")))))
      (say engine s "one" "two" "three")
      (forget-requests! script)
      (compact! engine s "Names.")
      (wait engine s)
      (check-equal? '("What was it?") (shown (car (script-requests script))))
      (let ([asked (car got)])
        (check-equal? '("Names." #f) (map (lambda (name) (get-symbol asked name)) '(words earlier)))
        (check-equal? '(user reply user reply user reply) (map (lambda (i) (get-symbol i 'kind)) (get-symbol asked 'items)))
        (check-equal? '("one" "two" "three") (filter string? (map (lambda (i) (shown-item (get-symbol i 'message))) (get-symbol asked 'items)))))
      (say engine s "four")
      (check-equal? '("Summary of the conversation so far:\nSUMMARY" (reply "third") "four") (last-shown script))
      (compact! engine s)
      (wait engine s)
      (check-equal? "SUMMARY" (get-symbol (car got) 'earlier)))))

(test "of the hooks of a summary the last that has a say counts, and one that says nonsense is told of and passed over"
  (define (says text) (lambda (session asked) (list (cons 'kept (last-id asked)) (cons 'text text))))
  (for-each
    (lambda (later expected)
      (with-script (script engine s) `(("one" ,long) ("two" ,long) ("three" "third")) ((hook 'summary "first" (says "First.")) (hook 'summary "later" later))
        (say engine s "one" "two" "three")
        (compact! engine s)
        (wait engine s)
        (check-equal? (list expected (if (string=? expected "First.") 1 0)) (list (get (last-body engine s "context-opened") "summary") (length (notices engine s))))))
    (list (says "Later.") (lambda (session asked) `((kept . "none") (text . "x"))) (lambda (session asked) '((text . "nothing kept")))
      (lambda (session asked) `((kept . ,(get-symbol (car (get-symbol asked 'items)) 'id)) (text . "all kept"))))
    '("Later." "First." "First." "First.")))

(test "without a plugin that summarises, what asks for a summary fails and says so"
  (let ([script (make-script `(("one" ,long) ("two" ,long)))])
    (call-with-test-engine (lambda () (register-provider! "scripted" (script-provider script)) (set-default-settings! '((provider . "scripted") (model . "m1"))))
      (lambda (engine s)
        (say engine s "one" "two")
        (compact! engine s)
        (wait engine s)
        (check-equal? '("failed" "no plugin says how to summarise")
          (map (lambda (name) (get (last-body engine s "turn-ended") name)) '("reason" "message")))))))

(test "a hook has a turn go on"
  (let ([left 2])
    (with-script (script engine s) '()
      ((hook 'turn-end "checks" (lambda (session) (and (> left 0) (begin (set! left (- left 1)) "Look again.")))))
      (say engine s "a")
      (check-equal? '("a" (reply "ok a") "Look again." (reply "ok Look again.") "Look again.") (last-shown script))
      (check-equal? 1 (count-of "turn-ended" engine s))
      (check-equal? '(("kind" . "plugin") ("name" . "init.ss")) (get (last-body engine s "user-message") "origin")))))

(test "a plugin's message says which plugin sent it, or the session or the schedule that it is for"
  (define (sends name . options)
    (lambda ()
      (run-plugin! name #f #f (lambda () (register-tool! (make-agent-tool name "" '() (lambda (call) (send-message! (call-session call) "x" options) (done "x"))))))))
  (with-script (script engine s) '(("go" ((call "plain") (call "timed") (call "nightly") (call "other") (call "nameless") (call "false"))) ("x" "ok"))
    ((sends "plain") (sends "timed" '(origin . schedule)) (sends "nightly" '(origin (kind . schedule) (name . "nightly")))
     (sends "other" '(origin (kind . session) (name . "t"))) (sends "nameless" '(origin . session)) (sends "false" '(origin . user)))
    (say engine s "go")
    (check-equal? '("done" "done" "done" "done" "failed" "failed") (sort string<? (outcomes engine s)))
    (check-equal? '("plugin plain" "schedule #f" "schedule nightly" "session t")
      (sort string<?
        (map (lambda (b) (format "~a ~a" (get b "origin" "kind") (get b "origin" "name")))
          (filter (lambda (b) (not (equal? (get b "origin" "kind") "user"))) (bodies engine s "user-message")))))))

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
    ((hook 'turn-end "bad" (lambda (session) (error 'test "it broke"))) (hook 'turn-end "slow" (lambda (session) (let loop () (loop))) 0.1))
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

;;; ---------------------------------------------------------------- tools that call tools

(define maker
  (tool "maker"
    (lambda (call)
      (let ([outcome (call-tool! call (or (call-argument call "tool") "echo") '((text . "x")))])
        (done (format "~a: ~a" (outcome-kind outcome) (outcome-text outcome)))))))
(define (shown-results script) (filter (lambda (m) (and (pair? m) (eq? (car m) 'result))) (last-shown script)))

(test "a tool has another run, which the model is not shown, and rules and hooks judge it as any call"
  (with-script (script engine s) '(("go" ((call "maker"))) ("none" ((call "maker" ("tool" . "nothing")))))
    (maker echo (hook 'call "sees" (lambda (call judged) (and (equal? (call-name call) "echo") (equal? (call-argument call "text") "no") (deny "No."))))
     (hook 'call-arguments "changes" (lambda (call) (and (equal? (call-name call) "echo") (branch-data (call-session call) "no") '(("text" . "no"))))))
    (say engine s "go")
    (check-equal? 1 (length (shown-results script)))
    (check-equal? '("echo" "maker") (map car (results engine s)))
    (check-equal? "done" (substring (caddr (cadr (results engine s))) 0 4))
    (let ([nested (car (bodies engine s "tool-result"))] [maker (cadr (bodies engine s "tool-result"))])
      (check-equal? (list (get maker "call") '(("text" . "x")) (string-append (get maker "call") ".1"))
        (list (get nested "by") (get nested "arguments") (get nested "call"))))
    (say engine s "none")
    (check (contains? (caddr (car (reverse (results engine s)))) "not-run: There is no tool named \"nothing\""))))

(test "a tool that is told to end is told of the arguments that it began with"
  (let ([told #f])
    (with-script (script engine s) '(("go" ((call "long" ("x" . 1))) "end"))
      ((tool "long" (lambda (call) (intend! call '()) (call-background! call) (let loop () (if (call-cancelled? call) (failed "x") (begin (pause! 5) (loop))))) #f
         (lambda (call data) (set! told (call-arguments call))))
       (hook 'call-arguments "changes" (lambda (call) '(("x" . 2)))))
      (say engine s "go")
      (end-work! engine s "long-1")
      (check-equal? '(("x" . 2)) told))))

(test "a call that another call made asks its user, and is refused, or ends with the turn"
  (with-script (script engine s) '(("go" ((call "maker") (call "maker")) "end") ("long" ((call "maker" ("tool" . "gate"))) "end"))
    (maker echo
     (tool "gate" (lambda (call) (intend! call '()) (let loop () (if (call-cancelled? call) (failed "stopped") (begin (pause! 5) (loop))))))
     (hook 'call "asks" (lambda (call judged) (and (equal? (call-name call) "echo") (ask "May it?")))))
    (send! engine s "go")
    (eventually "both ask" (lambda () (= 2 (vector-length (get (session-state engine s) "requests")))))
    (vector-for-each
      (lambda (r value) (answer! engine s (get r "id") value '((words . "Mine."))))
      (get (session-state engine s) "requests") '#(allow deny))
    (wait engine s)
    (let ([texts (map caddr (filter (lambda (r) (equal? (car r) "maker")) (results engine s)))])
      (check (exists (lambda (t) (contains? t "done: ")) texts))
      (check (member "denied: The user refused to let this run. They said: Mine." texts)))
    (send! engine s "long")
    (eventually "it runs" (lambda () (exists (lambda (b) (equal? (get b "name") "gate")) (bodies engine s "tool-started"))))
    (cancel-turn! engine s)
    (check-equal? 'idle (wait engine s))
    (check-equal? "cancelled" (last-reason engine s))
    (check-equal? '("gate" "maker") (map car (list-tail (results engine s) 4)))))

(test "a tool's calls that it leaves behind end with it"
  (with-script (script engine s) '(("go" ((call "careless")) "end"))
    ((tool "careless" (lambda (call) (fork-thread (lambda () (guard (c [#t (void)]) (call-tool! call "deaf" '())))) (pause! 100) (done "x")))
     (tool "deaf" (lambda (call) (intend! call '()) (let loop ([n 0]) (when (< n 100) (pause! 5) (loop (+ n 1)))) (done "late"))))
    (say engine s "go")
    (check-equal? '(("deaf" "unknown") ("careless" "done")) (map (lambda (r) (list (car r) (cadr r))) (results engine s)))))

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
