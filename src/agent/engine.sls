;;; What the parts that run sessions share: the agent, the threads at work in
;;; it, and saving on a session's behalf.
(library (agent engine)
  (export
    make-agent agent? agent-folder agent-registry agent-store agent-live agent-stage
    agent-stage-set! agent-client-tool agent-client-tool-set! agent-result-saved
    agent-result-saved-set! agent-problem agent-problem-set!

    run-session run-canceller-set! begin-call! end-call! begin-cancel! leave!

    state-of version-of agent-save! wake-session! busy-sessions session-busy? session-trouble
    cancel-model-call! stop-turn!
    lock-for! unlock-for! hold-lock!

    session-environment hook-limit hook-trouble view-of)
  (import (chezscheme) (ai) (agent json) (agent errors) (agent system) (agent apart) (agent live)
    (agent state) (agent store) (agent registry))

  (define-record-type agent (nongenerative) (sealed #t)
    (fields folder registry store live
            work        ; does all there is to do in a run's session
            mutex       ; guards the tables below
            changed
            runs        ; session -> run, while its thread is alive
            troubles    ; session -> what its thread raised
            calls       ; session -> the calls that threads look after
            cancelling  ; session -> those that were told to end
            locks       ; key -> (session . call)
            (mutable stage)          ; running, leaving or stopped
            (mutable problem)        ; why no turn may run, or #f
            (mutable client-tool)    ; a tool's JSON to an agent-tool, or #f
            (mutable result-saved))  ; told the session and the call
    (protocol
      (lambda (new)
        (lambda (folder registry store work)
          (new folder registry store (make-live) work (make-mutex) (make-condition) (string-table)
            (string-table) (string-table) (string-table) (string-table) 'running #f (lambda (tool) #f)
            (lambda (session call) (void)))))))

  (define (string-table) (make-hashtable string-hash string=?))

  (define-record-type run (nongenerative) (sealed #t)
    (fields session (mutable canceller)))

  (define-syntax with-agent
    (syntax-rules () [(_ agent body ...) (with-mutex (agent-mutex agent) body ...)]))

  (define (state-of agent session) (session-state (agent-store agent) session))
  (define (version-of agent session)
    (let ([store (agent-store agent)]) (with-store store (session-version store session))))

  ;; What the loop saves waits for a full disk.
  (define (agent-save! agent session expected . drafts)
    (save! (agent-store agent) session expected #t drafts))

  ;; ---------------------------------------------------------------- threads at work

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
      (let ([run (with-agent agent
                   (hashtable-delete! (agent-troubles agent) session)
                   (and (not (hashtable-contains? (agent-runs agent) session))
                        (let ([run (make-run session #f)])
                          (hashtable-set! (agent-runs agent) session run)
                          run)))])
        (when run (run! run)))))

  ;; #f when the call is there already. The caller holds the agent's mutex.
  (define (add-call! table session call)
    (let ([calls (hashtable-ref table session '())])
      (and (not (member call calls)) (begin (hashtable-set! table session (cons call calls)) #t))))
  (define (remove-call! table session call)
    (let ([left (remove call (hashtable-ref table session '()))])
      (if (null? left) (hashtable-delete! table session) (hashtable-set! table session left))))

  (define (begin-call! agent session call)
    (with-agent agent (add-call! (agent-calls agent) session call)))
  (define (begin-cancel! agent session call)
    (with-agent agent (add-call! (agent-cancelling agent) session call)))
  (define (end-call! agent session call)
    (with-agent agent
      (remove-call! (agent-calls agent) session call)
      (remove-call! (agent-cancelling agent) session call))
    (touch! (agent-store agent) session))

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

  ;; Ends the turn that is open, if one is, and takes back what waits.
  ;; DRAFTS-FOR gives what to save for a state, or #f.
  (define (stop-turn! agent session drafts-for)
    (save-when! (agent-store agent) session #f drafts-for)
    (when (state-cancelled? (state-of agent session)) (cancel-model-call! agent session))
    (wake-session! agent session))

  ;; ---------------------------------------------------------------- locks

  ;; Waits until the call has KEY, unless GIVE-UP? says to stop.
  (define (lock-for! agent session call key give-up?)
    (define me (cons session call))
    (define locks (agent-locks agent))
    (let loop ()
      (cond
        [(with-agent agent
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

  ;; ---------------------------------------------------------------- for plugins

  (define (session-environment state)
    (replace-fields (or (json-ref (state-created state) "environment") '())
      (or (state-setting state "environment") '())))

  (define hook-limit (make-parameter 10000))

  (define (hook-trouble name result)
    (case (car result)
      [(raised) (format "the hook ~s raised: ~a" name (condition-text (cadr result)))]
      [(left) (format "the hook ~s took longer than ~a ms" name (hook-limit))]
      [else (format "the hook ~s gave ~s" name (cadr result))]))

  (define (view-of agent session state)
    (make-session agent session (json-ref (state-created state) "folder"))))
