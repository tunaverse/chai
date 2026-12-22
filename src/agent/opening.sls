;;; Taking up the sessions that the last agent left, and leaving them to the
;;; next.
(library (agent opening)
  (export start-agent! stop-agent!)
  (import (chezscheme) (agent json) (agent errors) (agent system) (agent files) (agent state)
    (agent storage) (agent store) (agent registry) (agent engine) (agent loop))

  ;; How the last agent ended: stop, crash or reboot.
  (define (last-end from boot)
    (define last-boot (stored-meta from "boot"))
    (cond
      [(not last-boot) "stop"]
      [(not (string=? last-boot boot)) "reboot"]
      [(equal? (stored-meta from "ended") "stop") "stop"]
      [else "crash"]))

  ;; Those that can be read; a client is told of the others when it asks.
  (define (sessions-to-finish agent)
    (filter
      (lambda (session)
        (guard (c [(session-error? c) #f]) (not (idle? (state-of agent session)))))
      (unfinished-sessions (storage (agent-store agent)))))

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

  ;; What calls kept that have their result, or whose session is gone.
  (define (remove-old-work! agent unfinished)
    (define folder (agent-folder agent))
    (for-each
      (lambda (session)
        (if (member session unfinished)
            (let ([open (map call-state-id (open-calls (state-of agent session)))])
              (for-each
                (lambda (call) (unless (member call open) (remove-work-folder! folder session call)))
                (folder-list (work-folder folder session))))
            (remove-work-folder! folder session)))
      (folder-list (work-folder folder))))

  ;; That a session waits for its user is not the agent's fault, so a crash
  ;; then is not counted.
  (define (note-the-end! agent session after)
    (let ([state (state-of agent session)])
      (when (and (not (string=? after "stop")) (not (state-held state))
                 (or (string=? after "reboot") (null? (state-requests state))))
        (agent-save! agent session #f (draft "resumed" (object (field "after" after)))))))

  ;; #f when another agent has the folder. PROBLEM is why no turn may run, or
  ;; #f.
  (define (start-agent! folder registry problem)
    (let ([store (open-store folder)])
      (and store
           (let* ([agent (make-agent folder registry store run-session!)] [boot (boot-id)]
                  [after (last-end (storage store) boot)] [sessions (sessions-to-finish agent)])
             (agent-problem-set! agent problem)
             (set-meta! store "boot" boot)
             (set-meta! store "ended" "no")
             (for-each (lambda (session) (take-locks! agent session)) sessions)
             (remove-old-work! agent sessions)
             (for-each (lambda (session) (note-the-end! agent session after)) sessions)
             (for-each (lambda (session) (wake-session! agent session)) sessions)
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
    (set-meta! store "ended" "stop")
    (close-store! store)))
