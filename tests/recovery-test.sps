;;; An agent is killed at a chosen moment, and another takes up its sessions.
(import (chezscheme) (test) (support) (scenarios) (scripted) (agent) (agent plugin)
  (agent storage) (sqlite) (only (agent errors) condition-text) (only (agent system) path-join pause! monotonic-milliseconds))

(define (die! folder name)
  (system
    (format "exec ~a --libdirs '~a' --program ./~a/tests/recovery/dying-agent.so ~a ~a" (getenv "SCHEME")
      (getenv "LIBDIRS") (getenv "OBJ") name folder)))

(define-syntax after-dying
  (syntax-rules ()
    [(_ (agent folder name) body ...)
     (test name
       (let ([folder (new-folder)])
         (dynamic-wind
           void
           (lambda ()
             (die! folder name)
             (call-with-agent folder (scenario-plugins folder void) (lambda (agent) body ...)))
           (lambda () (remove-folder folder)))))]))

(define (last-reason agent s) (get (last-body agent s "turn-ended") "reason"))
(define (without-ends folder) (remove "ended" (ran folder)))

(after-dying (agent folder "reply")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? "halfwhole" (last-reply agent "s"))
  (check-equal? '("crash") (map (lambda (b) (get b "after")) (bodies agent "s" "resumed")))
  (check-equal? 2 (count-of "model-started" agent "s")))

;; It had not begun, so it is run again.
(after-dying (agent folder "before")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? '("done") (outcomes agent "s")))

(after-dying (agent folder "intended")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? 2 (count-of "tool-started" agent "s")))

(after-dying (agent folder "ran")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? '(("act" "done" "settled")) (results agent "s")))

(after-dying (agent folder "hook")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '("a") (without-ends folder)))

;; Nobody can tell what became of it, so the user is asked.
(after-dying (agent folder "lost")
  (check-equal? 'waiting (wait agent "s"))
  (check-equal? '("unknown") (outcomes agent "s"))
  (continue! agent "s")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? "end" (last-reply agent "s")))

(after-dying (agent folder "between")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? 1 (count-of "tool-result" agent "s"))
  (check-equal? "end" (last-reply agent "s")))

(after-dying (agent folder "asks")
  (check-equal? 'waiting (wait agent "s"))
  ;; That it waits for its user is not a crash of its own.
  (check-equal? 0 (count-of "resumed" agent "s"))
  (check-equal? 1 (count-of "request" agent "s"))
  (answer! agent "s" (get (vector-ref (get (session-state agent "s") "requests") 0) "id") "yes")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '(("asks" "done" "yes")) (results agent "s")))

(after-dying (agent folder "queue")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? "ok f2" (last-reply agent "s"))
  (check-equal? 3 (count-of "turn-ended" agent "s")))

(after-dying (agent folder "labelled")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? 2 (count-of "model-started" agent "s"))
  (check-equal? 1 (count-of "turn-ended" agent "s")))

(after-dying (agent folder "cancelled")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? "cancelled" (last-reason agent "s"))
  (check-equal? 1 (count-of "model-started" agent "s")))

(after-dying (agent folder "locked")
  ;; The call that had the lock when the agent died still has it.
  (send! agent "t" "waits")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? 'idle (wait agent "t"))
  (check-equal? '("a" "settled" "b") (without-ends folder)))

(after-dying (agent folder "parent")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '(("child" "done" "found")) (results agent "s"))
  (check-equal? '("a") (without-ends folder))
  (check-equal? 2 (length (list-sessions agent))))

(after-dying (agent folder "branch-summary")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? 1 (count-of "moved" agent "s"))
  (check-equal? 1 (count-of "summary-asked" agent "s"))
  (check-equal? "ok n" (last-reply agent "s"))
  (check-equal? "SUMMARY" (get (last-body agent "s" "moved") "summary")))

(after-dying (agent folder "compaction")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '("start" "compaction")
    (map (lambda (b) (get b "why")) (bodies agent "s" "context-opened"))))

;; The hooks of a turn's end run at most once.
(after-dying (agent folder "ended")
  (check-equal? 'idle (wait agent "s"))
  (check-equal? '("ended") (ran folder)))

(test "a session on which the agent dies twice waits for its user, and the others go on"
  (let ([folder (new-folder)])
    (die! folder "held")
    (die! folder "held")
    (call-with-agent folder (scenario-plugins folder void)
      (lambda (agent)
        (check-equal? 'waiting (wait agent "s"))
        (check (contains? (get (session-state agent "s") "reason") "crashed twice"))
        (let ([other (create-session! agent folder)])
          (say agent other "x")
          (check-equal? "ok x" (last-reply agent other)))
        (continue! agent "s")
        (check-equal? 'idle (wait agent "s"))
        (check-equal? "halfwhole" (last-reply agent "s"))))
    (remove-folder folder)))

(define (close-in-a-reply folder patience)
  (let ([agent (open-agent (path-join folder "data") (scenario-plugins folder void))])
    (create-session! agent folder '() "s")
    (send! agent "s" "reply2")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state agent "s") "reason"))))
    (close-agent agent patience)))

(test "an agent that is closed lets a reply finish, or leaves it to the next, and neither is a crash"
  (for-each
    (lambda (patience requests)
      (let ([folder (new-folder)])
        (close-in-a-reply folder patience)
        (call-with-agent folder (scenario-plugins folder void)
          (lambda (agent)
            (check-equal? 'idle (wait agent "s"))
            (check-equal? "done" (last-reason agent "s"))
            (check-equal? requests (count-of "model-started" agent "s"))
            (check-equal? 0 (count-of "resumed" agent "s"))
            (check-equal? 0 (count-of "message-abandoned" agent "s"))))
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
    (call-with-agent folder (scenario-plugins folder void)
      (lambda (agent)
        (check-equal? 'waiting (wait agent "s"))
        (check (contains? (get (session-state agent "s") "reason") "restarted"))
        (check-equal? 1 (count-of "model-started" agent "s"))
        (continue! agent "s")
        (check-equal? 'idle (wait agent "s"))
        (check-equal? "halfwhole" (last-reply agent "s"))))
    (remove-folder folder)))

(test "an agent that is closed while a tool acts leaves its folder to the next once the tool has ended"
  (let* ([folder (new-folder)] [paid 0] [script (make-script '(("go" ((call "pay")) "end")))]
         [plugins
          (scripted-plugins script
            (tool "pay"
              (lambda (call) (intend! call '()) (pause! 300) (set! paid (+ paid 1)) (done "paid"))
              (lambda (call data) (if (= paid 0) 'not-started (done "paid already")))))]
         [agent (open-agent (path-join folder "data") plugins)])
    (create-session! agent (work-folder-of folder) '() "s")
    (send! agent "s" "go")
    (eventually "it began" (lambda () (pair? (bodies agent "s" "tool-started"))))
    (let ([start (monotonic-milliseconds)])
      (close-agent agent)
      (check (< (- (monotonic-milliseconds) start) 200)))
    (check-raises (lambda (c) (contains? (condition-text c) "another agent has this folder open"))
      (open-agent (path-join folder "data") plugins))
    (eventually "the folder is free"
      (lambda () (guard (c [#t #f]) (set! agent (open-agent (path-join folder "data") plugins)) #t)))
    (check-equal? 'idle (wait agent "s"))
    (check-equal? '(("pay" "done" "paid already")) (results agent "s"))
    (check-equal? 1 paid)
    (close-agent agent)
    (remove-folder folder)))

(test "a subagent's session that cannot be read ends the call that waits for it, once"
  (let* ([folder (new-folder)] [log (open-output-string)]
         [run
          (lambda (call)
            (let ([child (create-child-session! call)])
              (send-message! child "dig" "task")
              (let-values ([(reason why) (wait-for-session child)]) (done (session-last-reply child)))))]
         [plugins
          (scripted-plugins (make-script '(("go" ((call "child")) "end") ("dig" ((call "asks")) "found")))
            (tool "child" (lambda (call) (create-child-session! call) (intend! call '()) (run call)) (lambda (call data) (run call)))
            (tool "asks" (lambda (call) (done (ask-user! call "?")))))])
    (call-with-agent folder plugins
      (lambda (agent)
        (create-session! agent (work-folder-of folder) '() "s")
        (send! agent "s" "go")
        (eventually "the child asks"
          (lambda ()
            (let ([child (find (lambda (e) (get e "parent")) (list-sessions agent))])
              (and child (pair? (bodies agent (get child "session") "request"))))))))
    (call-with-database folder
      (lambda (changes) (sqlite-execute changes "UPDATE record SET body = '{' WHERE session LIKE 's.%' AND n = 3")))
    (parameterize ([console-error-port log])
      (call-with-agent folder plugins
        (lambda (agent)
          (check-equal? 'waiting (wait agent "s"))
          (check-equal? '("unknown") (outcomes agent "s"))
          (check (contains? (caddr (car (results agent "s"))) "cannot be read"))
          (continue! agent "s")
          (check-equal? 'idle (wait agent "s"))
          (delete-session! agent "s")
          (check-equal? '() (list-sessions agent)))))
    (check-equal? "" (get-output-string log))
    (remove-folder folder)))

(test "deleting a session that waits ends what it began, and gives up its locks"
  (let ([folder (new-folder)])
    (die! folder "locked")
    (call-with-database folder (lambda (changes) (set-stored-meta! changes "boot" "another")))
    (call-with-agent folder (scenario-plugins folder void)
      (lambda (agent)
        (check-equal? 'waiting (wait agent "s"))
        (send! agent "t" "waits")
        (pause! 200)
        (check-equal? '("a") (ran folder))
        (delete-session! agent "s")
        (check-equal? '("a" "settled") (remove "b" (without-ends folder)))
        (check-equal? 'idle (wait agent "t"))
        (check-equal? '("a" "settled" "b") (without-ends folder))
        (check-equal? 1 (length (list-sessions agent)))))
    (remove-folder folder)))
