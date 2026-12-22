(library (agent engine)
  (export
    make-agent agent? agent-folder agent-registry agent-store agent-live agent-stage
    agent-stage-set! agent-presence agent-problem agent-problem-set!

    run-session run-failure run-canceller-set! fail-run! begin-call! end-call! begin-cancel!
    forget-cancel! calls-at-work? leave!

    state-of version-of agent-save! wake-session! busy-sessions session-busy? session-trouble
    cancel-model-call! stop-turn!
    lock-for! unlock-for! hold-lock!

    settings-to-save session-environment command-environment hook-limit hook-trouble view-of)
  (import (chezscheme) (only (process) environment-variables) (ai) (agent json) (agent errors)
    (agent system) (agent apart) (agent live) (agent presence) (agent state) (agent store)
    (agent registry))

  (define-record-type agent (nongenerative) (sealed #t)
    (fields folder registry store live presence
            work        ; does all there is to do in a run's session
            mutex       ; guards the tables below
            changed
            runs        ; session -> run, while its thread is alive
            troubles    ; session -> what its thread raised
            calls       ; session -> (call . what tells its tool to end) ..., of
                        ; those that threads look after
            cancelling  ; session -> (call . #t) ..., of those that were told to end
            locks       ; key -> (session . call)
            (mutable stage)          ; running, leaving or stopped
            (mutable problem))       ; why no turn may run, or #f
    (protocol
      (lambda (new)
        (lambda (folder registry store work)
          (new folder registry store (make-live) (make-presence) work (make-mutex) (make-condition)
            (string-table) (string-table) (string-table) (string-table) (string-table) 'running
            #f)))))

  (define (string-table) (make-hashtable string-hash string=?))

  (define-record-type run (nongenerative) (sealed #t)
    (fields session (mutable canceller)
            (mutable failure)))   ; what a thread of its calls raised, or #f

  (define-syntax with-agent
    (syntax-rules () [(_ agent body ...) (undisturbed (with-mutex (agent-mutex agent) body ...))]))

  (define (state-of agent session) (session-state (agent-store agent) session))
  (define (version-of agent session)
    (let ([store (agent-store agent)]) (with-store store (session-version store session))))

  ;; What the loop saves waits for a full disk.
  (define (agent-save! agent session expected . drafts)
    (save-patiently! (agent-store agent) session expected drafts))

  (define (busy-sessions agent)
    (with-agent agent (vector->list (hashtable-keys (agent-runs agent)))))
  (define (session-busy? agent session)
    (with-agent agent (hashtable-contains? (agent-runs agent) session)))
  (define (session-trouble agent session)
    (with-agent agent (hashtable-ref (agent-troubles agent) session #f)))

  (define states-kept 50)

  ;; What a session did is on the disk, so only those at work must stay in
  ;; memory.
  (define (forget-idle! agent)
    (let ([busy (busy-sessions agent)])
      (forget-states! (agent-store agent) states-kept (lambda (session) (member session busy)))))

  ;; To be called after a record from outside the session's own thread.
  (define (wake-session! agent session)
    (define (run! run)
      (start-thread (lambda () ((agent-work agent) agent run))
        (lambda (c)
          (with-agent agent
            (when (eq? (hashtable-ref (agent-runs agent) session #f) run)
              (hashtable-delete! (agent-runs agent) session))
            (when (and c (not (session-gone? c)))
              (hashtable-set! (agent-troubles agent) session (condition-text c)))
            (condition-broadcast (agent-changed agent)))
          (when (and c (not (session-gone? c))) (report session c))
          (touch! (agent-store agent) session)
          (forget-idle! agent))))
    (when (and (not (agent-problem agent)) (eq? (agent-stage agent) 'running)
               (guard (c [(session-error? c) #f]) (work-left? (state-of agent session))))
      (undisturbed
        (let ([run (with-agent agent
                     (hashtable-delete! (agent-troubles agent) session)
                     (and (not (hashtable-contains? (agent-runs agent) session))
                          (let ([run (make-run session #f #f)])
                            (hashtable-set! (agent-runs agent) session run)
                            run)))])
          (when run (run! run))))))

  ;; Ends the session's run with C, so that the user is told and nothing is
  ;; tried again before he says so. False when there is no run.
  (define (fail-run! agent session c)
    (with-agent agent
      (let ([run (hashtable-ref (agent-runs agent) session #f)])
        (and run (begin (run-failure-set! run c) #t)))))

  ;; #f when the call is there already. The caller holds the agent's mutex.
  (define (add-call! table session call value)
    (let ([calls (hashtable-ref table session '())])
      (and (not (assoc call calls))
           (begin (hashtable-set! table session (cons (cons call value) calls)) #t))))
  (define (remove-call! table session call)
    (let ([left (remp (lambda (c) (string=? (car c) call)) (hashtable-ref table session '()))])
      (if (null? left) (hashtable-delete! table session) (hashtable-set! table session left))))

  (define (begin-call! agent session call stop!)
    (with-agent agent (add-call! (agent-calls agent) session call stop!)))
  (define (begin-cancel! agent session call)
    (with-agent agent (add-call! (agent-cancelling agent) session call #t)))
  (define (forget-cancel! agent session call)
    (with-agent agent (remove-call! (agent-cancelling agent) session call)))
  (define (end-call! agent session call)
    (with-agent agent
      (remove-call! (agent-calls agent) session call)
      (remove-call! (agent-cancelling agent) session call))
    (touch! (agent-store agent) session))

  (define (calls-at-work? agent)
    (with-agent agent (> (hashtable-size (agent-calls agent)) 0)))

  ;; Whether RUN had nothing more to do and has left: no call is under way,
  ;; and NOTHING-NEW?, asked while nobody can wake the session, says so too.
  (define (leave! agent run nothing-new?)
    (with-agent agent
      (and (not (hashtable-contains? (agent-calls agent) (run-session run)))
           (nothing-new?)
           (begin (hashtable-delete! (agent-runs agent) (run-session run)) #t))))

  (define (cancel-model-call! agent session)
    (let ([canceller (with-agent agent
                       (let ([run (hashtable-ref (agent-runs agent) session #f)])
                         (and run (run-canceller run))))])
      (when canceller (cancel! canceller))))

  ;; When the cancel cannot be saved, what goes on is stopped all the same:
  ;; it can be what fills the disk.
  (define (stop-turn! agent session drafts-for)
    (guard (c [(disk-trouble? c)
               (cancel-model-call! agent session)
               (for-each (lambda (call) ((cdr call)))
                 (with-agent agent (hashtable-ref (agent-calls agent) session '())))
               (raise c)])
      (save-when! (agent-store agent) session drafts-for))
    (when (state-cancelled? (state-of agent session)) (cancel-model-call! agent session))
    (wake-session! agent session))

  (define (lock-for! agent session call key give-up?)
    (define me (cons session call))
    (define locks (agent-locks agent))
    (let loop ()
      (cond
        ;; A wait, so not undisturbed.
        [(with-mutex (agent-mutex agent)
           (let ([owner (hashtable-ref locks key #f)])
             (cond
               [(or (not owner) (equal? owner me)) (hashtable-set! locks key me) #t]
               [else
                (condition-wait (agent-changed agent) (agent-mutex agent) (deadline-after 100))
                #f])))
         #t]
        [(give-up?) #f]
        [else (loop)])))

  (define (hold-lock! agent session call key)
    (with-agent agent (hashtable-set! (agent-locks agent) key (cons session call))))

  (define (unlock-for! agent session call)
    (define me (cons session call))
    (define locks (agent-locks agent))
    (with-agent agent
      (vector-for-each
        (lambda (key) (when (equal? (hashtable-ref locks key #f) me) (hashtable-delete! locks key)))
        (hashtable-keys locks))
      (condition-broadcast (agent-changed agent))))

  ;; A client can give its whole environment, keys included.
  (define (settings-to-save agent settings)
    (map (lambda (s)
           (if (and (string=? (car s) "environment") (cdr s))
               (cons (car s) (without-keys (agent-registry agent) (cdr s)))
               s))
         settings))

  (define (session-environment state)
    (replace-fields (or (json-ref (state-created state) "environment") '())
      (or (state-setting state "environment") '())))

  ;; What a command prints is saved, and sent to a provider.
  (define (command-environment agent state)
    (without-keys (agent-registry agent)
      (replace-fields (environment-variables) (session-environment state))))

  (define hook-limit (make-parameter 10000))

  (define (hook-trouble name result)
    (case (car result)
      [(raised) (format "the hook ~s raised: ~a" name (condition-text (cadr result)))]
      [(left) (format "the hook ~s took longer than ~a ms" name (hook-limit))]
      [else (format "the hook ~s gave ~s" name (cadr result))]))

  (define (view-of agent session state)
    (make-session agent session (json-ref (state-created state) "folder"))))
