(library (agent opening)
  (export start-agent! stop-agent!)
  (import (chezscheme) (agent json) (agent errors) (agent system) (agent files) (agent state)
    (agent storage) (agent store) (agent registry) (agent engine) (agent loop))

  (define (last-end from boot)
    (define last-boot (stored-meta from "boot"))
    (cond
      [(not last-boot) "stop"]
      [(not (string=? last-boot boot)) "reboot"]
      [(equal? (stored-meta from "ended") "stop") "stop"]
      [else "crash"]))

  (define (readable? agent session)
    (guard (c [(session-error? c) #f])
      (state-of agent session)
      #t))

  ;; Before anything runs: a call that waits for a lock must not overtake one
  ;; that had it.
  (define (take-locks! agent session)
    (for-each
      (lambda (c)
        (when (eq? (call-state-status c) 'started)
          (for-each (lambda (key) (hold-lock! agent session (call-state-id c) key))
            (call-state-locks c))))
      (state-calls (state-of agent session))))

  (define (folder-list path) (if (file-directory? path) (directory-list path) '()))

  ;; Of a session that cannot be read all is kept, as its records can be put
  ;; right.
  (define (remove-old-work! agent sessions unreadable)
    (define folder (agent-folder agent))
    (for-each
      (lambda (session)
        (cond
          [(member session sessions)
           (let ([open (map call-state-id (open-calls (state-of agent session)))])
             (for-each
               (lambda (call) (unless (member call open) (remove-work-folder! folder session call)))
               (folder-list (work-folder folder session))))]
          [(not (member session unreadable)) (remove-work-folder! folder session)]))
      (folder-list (work-folder folder))))

  ;; That a session waits for its user is not the agent's fault, so a crash
  ;; then is not counted.
  (define (note-the-end! agent session after)
    (let ([state (state-of agent session)])
      (when (and (not (string=? after "stop")) (not (state-stopped? state))
                 (or (string=? after "reboot") (null? (state-requests state))))
        (agent-save! agent session #f (draft "resumed" (object (field "after" after)))))))

  ;; Gives the sessions to go on with. What this agent finds of the one before
  ;; is overwritten last, or a kill among these saves would have the next one
  ;; take a reboot for a crash.
  (define (take-over! agent)
    (define store (agent-store agent))
    (define boot (boot-id))
    (define after (last-end (storage store) boot))
    (let*-values ([(readable unreadable)
                   (partition (lambda (session) (readable? agent session))
                     (unfinished-sessions (storage store)))]
                  [(sessions) (remp (lambda (session) (idle? (state-of agent session))) readable)])
      (for-each (lambda (session) (take-locks! agent session)) sessions)
      (remove-old-work! agent sessions unreadable)
      (for-each (lambda (session) (note-the-end! agent session after)) sessions)
      (set-meta-patiently! store "boot" boot)
      (set-meta-patiently! store "ended" "no")
      sessions))

  ;; #f when another agent has the folder. LOAD! fills the registry once this
  ;; one has it, and gives why no turn may run, or #f.
  (define (start-agent! folder registry load!)
    (let ([store (open-store folder)])
      (and store
           (let ([agent (make-agent folder registry store run-session!)])
             (keep-folder-while! store (lambda () (calls-at-work? agent)))
             (for-each (lambda (session) (wake-session! agent session))
               (guard (c [#t (close-store! store) (raise c)])
                 (agent-problem-set! agent (load!))
                 (take-over! agent)))
             agent))))

  (define cancel-patience 3000)

  ;; A session stops where the next agent takes it up. Replies have PATIENCE
  ;; milliseconds to finish, as each is paid for; one cut short is asked for
  ;; again. Calls are left as a crash would leave them.
  (define (stop-agent! agent patience)
    (define store (agent-store agent))
    (define (wait-for-sessions ms)
      (define end (+ (monotonic-milliseconds) ms))
      (let loop ()
        (unless (or (null? (busy-sessions agent)) (> (monotonic-milliseconds) end))
          (pause! 5)
          (loop))))
    (agent-stage-set! agent 'leaving)
    (for-each (lambda (session) (touch! store session)) (busy-sessions agent))
    (wait-for-sessions patience)
    (agent-stage-set! agent 'stopped)
    (for-each (lambda (session) (cancel-model-call! agent session)) (busy-sessions agent))
    (wait-for-sessions cancel-patience)
    ;; Not worth a wait for a full disk: the next agent takes it for a crash.
    (guard (c [(disk-trouble? c) (void)]) (set-meta! store "ended" "stop"))
    (close-store! store)))
