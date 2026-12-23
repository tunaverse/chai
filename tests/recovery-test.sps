;;; An engine is killed at a chosen moment, and another takes up its sessions.
(import (chezscheme) (test) (support) (scenarios) (scripted) (chai engine) (chai plugin)
  (chai engine storage) (sqlite) (only (chai engine errors) condition-text) (only (chai engine system) path-join pause! monotonic-milliseconds))

(define (die! folder name)
  (system
    (format "exec ~a --libdirs '~a' --program ./~a/tests/recovery/dying-engine.so ~a ~a" (getenv "SCHEME")
      (getenv "LIBDIRS") (getenv "OBJ") name folder)))

(define-syntax after-dying
  (syntax-rules ()
    [(_ (engine folder name) body ...)
     (test name
       (let ([folder (new-folder)])
         (dynamic-wind
           void
           (lambda ()
             (die! folder name)
             (call-with-engine folder (scenario-plugins folder void) (lambda (engine) body ...)))
           (lambda () (remove-folder folder)))))]))

(define (last-reason engine s) (get (last-body engine s "turn-ended") "reason"))
(define (without-ends folder) (remove "ended" (ran folder)))

(after-dying (engine folder "reply")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? "halfwhole" (last-reply engine "s"))
  (check-equal? '("crash") (map (lambda (b) (get b "after")) (bodies engine "s" "resumed")))
  (check-equal? 2 (count-of "model-started" engine "s")))

;; It had not begun, so it is run again.
(after-dying (engine folder "before")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? '("done") (outcomes engine "s")))

(after-dying (engine folder "intended")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? 2 (count-of "tool-started" engine "s")))

(after-dying (engine folder "ran")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? '(("act" "done" "settled")) (results engine "s")))

(after-dying (engine folder "hook")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("a") (without-ends folder)))

;; Nobody can tell what became of it, so the user is asked.
(after-dying (engine folder "lost")
  (check-equal? 'waiting (wait engine "s"))
  (check-equal? '("unknown") (outcomes engine "s"))
  (continue! engine "s")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? "end" (last-reply engine "s")))

(after-dying (engine folder "between")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? 1 (count-of "tool-result" engine "s"))
  (check-equal? "end" (last-reply engine "s")))

(after-dying (engine folder "asks")
  (check-equal? 'waiting (wait engine "s"))
  ;; That it waits for its user is not a crash of its own.
  (check-equal? 0 (count-of "resumed" engine "s"))
  (check-equal? 1 (count-of "request" engine "s"))
  (answer! engine "s" (get (vector-ref (get (session-state engine "s") "requests") 0) "id") "yes")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '(("asks" "done" "yes")) (results engine "s")))

(after-dying (engine folder "queue")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? "ok f2" (last-reply engine "s"))
  (check-equal? 3 (count-of "turn-ended" engine "s")))

(after-dying (engine folder "labelled")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? 2 (count-of "model-started" engine "s"))
  (check-equal? 1 (count-of "turn-ended" engine "s")))

(after-dying (engine folder "cancelled")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? "cancelled" (last-reason engine "s"))
  (check-equal? 1 (count-of "model-started" engine "s")))

(after-dying (engine folder "locked")
  ;; The call that had the lock when the engine died still has it.
  (send! engine "t" "waits")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? 'idle (wait engine "t"))
  (check-equal? '("a" "settled" "b") (without-ends folder)))

(after-dying (engine folder "parent")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '(("child" "done" "found")) (results engine "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? 2 (length (list-sessions engine))))

(after-dying (engine folder "background")
  (eventually "the work ends" (lambda () (pair? (bodies engine "s" "work-ended"))))
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? '(("act" "running")) (map (lambda (r) (list (car r) (cadr r))) (results engine "s")))
  (check-equal? '(1 1) (list (count-of "work-ended" engine "s") (count-of "work-told" engine "s"))))

;; Work that no call began is begun once, whenever Chai dies.
(define-syntax after-dying-at-work
  (syntax-rules ()
    [(_ name started said)
     (after-dying (engine folder name)
       (eventually "the work ends" (lambda () (pair? (bodies engine "s" "work-told"))))
       (check-equal? 'idle (wait engine "s"))
       (check-equal? '("a") (without-ends folder))
       (check-equal? (list 1 started 1 1) (map (lambda (type) (count-of type engine "s")) '("work-begun" "work-started" "work-ended" "work-told")))
       (check-equal? said (get (vector-ref (get (last-body engine "s" "work-ended") "parts") 0) "text")))]))
(after-dying-at-work "begun-before" 1 "a")
(after-dying-at-work "begun-intended" 2 "a")
(after-dying-at-work "begun-ran" 1 "settled")

;; The message had been sent when the engine died, but not that it was.
(after-dying (engine folder "messages")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("running" "done") (outcomes engine "s"))
  (let ([child (get (car (bodies engine "s" "tool-result")) "child")])
    (eventually "it ends" (lambda () (null? (vector->list (get (session-state engine "s") "work")))))
    (check-equal? '("help" "hi") (map (lambda (b) (get (vector-ref (get b "parts") 0) "text")) (bodies engine child "user-message")))))

(after-dying (engine folder "nested")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("a" "b" "c") (without-ends folder))
  (check-equal? '(("act" "done" "a") ("act" "done" "settled") ("act" "done" "c") ("maker" "done" "a settled c")) (results engine "s")))

(after-dying (engine folder "branch-summary")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? 1 (count-of "moved" engine "s"))
  (check-equal? 1 (count-of "summary-asked" engine "s"))
  (check-equal? "ok n" (last-reply engine "s"))
  (check-equal? "SUMMARY" (get (last-body engine "s" "moved") "summary")))

(after-dying (engine folder "compaction")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("start" "compaction")
    (map (lambda (b) (get b "why")) (bodies engine "s" "context-opened"))))

;; The hooks of a turn's end run at most once.
(after-dying (engine folder "ended")
  (check-equal? 'idle (wait engine "s"))
  (check-equal? '("ended") (ran folder)))

(test "a session on which Chai dies twice waits for its user, and the others go on"
  (let ([folder (new-folder)])
    (die! folder "held")
    (die! folder "held")
    (call-with-engine folder (scenario-plugins folder void)
      (lambda (engine)
        (check-equal? 'waiting (wait engine "s"))
        (check (contains? (get (session-state engine "s") "reason") "crashed twice"))
        (let ([other (create-session! engine folder)])
          (say engine other "x")
          (check-equal? "ok x" (last-reply engine other)))
        (continue! engine "s")
        (check-equal? 'idle (wait engine "s"))
        (check-equal? "halfwhole" (last-reply engine "s"))))
    (remove-folder folder)))

(define (close-in-a-reply folder patience)
  (let ([engine (open-engine (path-join folder "data") (scenario-plugins folder void))])
    (create-session! engine folder '() "s")
    (send! engine "s" "reply2")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine "s") "reason"))))
    (close-engine engine patience)))

(test "an engine that is closed lets a reply finish, or leaves it to the next, and neither is a crash"
  (for-each
    (lambda (patience requests)
      (let ([folder (new-folder)])
        (close-in-a-reply folder patience)
        (call-with-engine folder (scenario-plugins folder void)
          (lambda (engine)
            (check-equal? 'idle (wait engine "s"))
            (check-equal? "done" (last-reason engine "s"))
            (check-equal? requests (count-of "model-started" engine "s"))
            (check-equal? 0 (count-of "resumed" engine "s"))
            (check-equal? 0 (count-of "message-abandoned" engine "s"))))
        (remove-folder folder)))
    '(10000 0) '(1 2)))

(define (call-with-database folder procedure)
  (let ([database (open-storage (path-join folder "data" "sessions.db"))])
    (call-with-changes database procedure)
    (close-storage! database)))

(test "after a reboot turns wait for the user"
  (let ([folder (new-folder)])
    (die! folder "reply")
    (call-with-database folder (lambda (changes) (set-stored-meta! changes "boot" "another")))
    (call-with-engine folder (scenario-plugins folder void)
      (lambda (engine)
        (check-equal? 'waiting (wait engine "s"))
        (check (contains? (get (session-state engine "s") "reason") "restarted"))
        (check-equal? 1 (count-of "model-started" engine "s"))
        (continue! engine "s")
        (check-equal? 'idle (wait engine "s"))
        (check-equal? "halfwhole" (last-reply engine "s"))))
    (remove-folder folder)))

(test "an engine that is closed while a tool acts leaves its folder to the next once the tool has ended"
  (let* ([folder (new-folder)] [paid 0] [script (make-script '(("go" ((call "pay")) "end")))]
         [plugins
          (scripted-plugins script
            (tool "pay"
              (lambda (call) (intend! call '()) (pause! 300) (set! paid (+ paid 1)) (done "paid"))
              (lambda (call data) (if (= paid 0) 'not-started (done "paid already")))))]
         [engine (open-engine (path-join folder "data") plugins)])
    (create-session! engine (work-folder-of folder) '() "s")
    (send! engine "s" "go")
    (eventually "it began" (lambda () (pair? (bodies engine "s" "tool-started"))))
    (let ([start (monotonic-milliseconds)])
      (close-engine engine)
      (check (< (- (monotonic-milliseconds) start) 200)))
    (check-raises (lambda (c) (contains? (condition-text c) "another Chai has this folder open"))
      (open-engine (path-join folder "data") plugins))
    (eventually "the folder is free"
      (lambda () (guard (c [#t #f]) (set! engine (open-engine (path-join folder "data") plugins)) #t)))
    (check-equal? 'idle (wait engine "s"))
    (check-equal? '(("pay" "done" "paid already")) (results engine "s"))
    (check-equal? 1 paid)
    (close-engine engine)
    (remove-folder folder)))

(test "a subagent's session that cannot be read ends the call that waits for it, once"
  (let* ([folder (new-folder)] [log (open-output-string)]
         [run
          (lambda (call)
            (let ([child (create-child-session! call)])
              (send-message! child "dig" '((request . "task")))
              (let-values ([(reason why) (wait-for-session child)]) (done (session-last-reply child)))))]
         [plugins
          (scripted-plugins (make-script '(("go" ((call "child")) "end") ("dig" ((call "asks")) "found")))
            (tool "child" (lambda (call) (create-child-session! call) (intend! call '()) (run call)) (lambda (call data) (run call)))
            (tool "asks" (lambda (call) (done (ask-user! call "?")))))])
    (call-with-engine folder plugins
      (lambda (engine)
        (create-session! engine (work-folder-of folder) '() "s")
        (send! engine "s" "go")
        (eventually "the child asks"
          (lambda ()
            (let ([child (find (lambda (e) (get e "parent")) (list-sessions engine))])
              (and child (pair? (bodies engine (get child "session") "request"))))))))
    (wait-for-folder folder)
    (call-with-database folder
      (lambda (changes) (sqlite-execute changes "UPDATE record SET body = '{' WHERE session LIKE 's.%' AND n = 3")))
    (parameterize ([console-error-port log])
      (call-with-engine folder plugins
        (lambda (engine)
          (check-equal? 'waiting (wait engine "s"))
          (check-equal? '("unknown") (outcomes engine "s"))
          (check (contains? (caddr (car (results engine "s"))) "cannot be read"))
          (continue! engine "s")
          (check-equal? 'idle (wait engine "s"))
          (delete-session! engine "s")
          (check-equal? '() (list-sessions engine)))))
    (check-equal? "" (get-output-string log))
    (remove-folder folder)))

(test "deleting a session that waits ends what it began, and gives up its locks"
  (let ([folder (new-folder)])
    (die! folder "locked")
    (call-with-database folder (lambda (changes) (set-stored-meta! changes "boot" "another")))
    (call-with-engine folder (scenario-plugins folder void)
      (lambda (engine)
        (check-equal? 'waiting (wait engine "s"))
        (send! engine "t" "waits")
        (pause! 200)
        (check-equal? '("a") (ran folder))
        (delete-session! engine "s")
        (check-equal? '("a" "settled") (remove "b" (without-ends folder)))
        (check-equal? 'idle (wait engine "t"))
        (check-equal? '("a" "settled" "b") (without-ends folder))
        (check-equal? 1 (length (list-sessions engine)))))
    (remove-folder folder)))
