(library (chai engine core)
  (export
    new-engine engine? engine-folder engine-registry engine-store engine-live engine-stage
    engine-stage-set! engine-presence engine-problem engine-problem-set!

    run-session run-failure run-canceller-set! fail-run! begin-call! end-call! begin-cancel!
    forget-cancel! calls-at-work? leave!

    state-of version-of engine-save! wake-session! busy-sessions session-busy? session-trouble
    cancel-model-call! stop-turn!
    lock-for! unlock-for! hold-lock!

    settings-to-save session-environment command-environment hook-limit hook-trouble view-of)
  (import (chezscheme) (only (process) environment-variables) (ai) (chai engine json) (chai engine errors)
    (chai engine system) (chai engine apart) (chai engine live) (chai engine presence) (chai engine state) (chai engine store)
    (chai engine registry))

  (define-record-type (engine new-engine engine?) (nongenerative) (sealed #t)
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

  (define-syntax with-engine
    (syntax-rules () [(_ engine body ...) (undisturbed (with-mutex (engine-mutex engine) body ...))]))

  (define (state-of engine session) (session-state (engine-store engine) session))
  (define (version-of engine session)
    (let ([store (engine-store engine)]) (with-store store (session-version store session))))

  ;; What the loop saves waits for a full disk.
  (define (engine-save! engine session expected . drafts)
    (save-patiently! (engine-store engine) session expected drafts))

  (define (busy-sessions engine)
    (with-engine engine (vector->list (hashtable-keys (engine-runs engine)))))
  (define (session-busy? engine session)
    (with-engine engine (hashtable-contains? (engine-runs engine) session)))
  (define (session-trouble engine session)
    (with-engine engine (hashtable-ref (engine-troubles engine) session #f)))

  (define states-kept 50)

  ;; What a session did is on the disk, so only those at work must stay in
  ;; memory.
  (define (forget-idle! engine)
    (let ([busy (busy-sessions engine)])
      (forget-states! (engine-store engine) states-kept (lambda (session) (member session busy)))))

  ;; To be called after a record from outside the session's own thread.
  (define (wake-session! engine session)
    (define (run! run)
      (start-thread (lambda () ((engine-work engine) engine run))
        (lambda (c)
          (with-engine engine
            (when (eq? (hashtable-ref (engine-runs engine) session #f) run)
              (hashtable-delete! (engine-runs engine) session))
            (when (and c (not (session-gone? c)))
              (hashtable-set! (engine-troubles engine) session (condition-text c)))
            (condition-broadcast (engine-changed engine)))
          (when (and c (not (session-gone? c))) (report session c))
          (touch! (engine-store engine) session)
          (forget-idle! engine))))
    (when (and (not (engine-problem engine)) (eq? (engine-stage engine) 'running)
               (guard (c [(session-error? c) #f]) (work-left? (state-of engine session))))
      (undisturbed
        (let ([run (with-engine engine
                     (hashtable-delete! (engine-troubles engine) session)
                     (and (not (hashtable-contains? (engine-runs engine) session))
                          (let ([run (make-run session #f #f)])
                            (hashtable-set! (engine-runs engine) session run)
                            run)))])
          (when run (run! run))))))

  ;; Ends the session's run with C, so that the user is told and nothing is
  ;; tried again before he says so. False when there is no run.
  (define (fail-run! engine session c)
    (with-engine engine
      (let ([run (hashtable-ref (engine-runs engine) session #f)])
        (and run (begin (run-failure-set! run c) #t)))))

  ;; #f when the call is there already. The caller holds the engine's mutex.
  (define (add-call! table session call value)
    (let ([calls (hashtable-ref table session '())])
      (and (not (assoc call calls))
           (begin (hashtable-set! table session (cons (cons call value) calls)) #t))))
  (define (remove-call! table session call)
    (let ([left (remp (lambda (c) (string=? (car c) call)) (hashtable-ref table session '()))])
      (if (null? left) (hashtable-delete! table session) (hashtable-set! table session left))))

  (define (begin-call! engine session call stop!)
    (with-engine engine (add-call! (engine-calls engine) session call stop!)))
  (define (begin-cancel! engine session call)
    (with-engine engine (add-call! (engine-cancelling engine) session call #t)))
  (define (forget-cancel! engine session call)
    (with-engine engine (remove-call! (engine-cancelling engine) session call)))
  (define (end-call! engine session call)
    (with-engine engine
      (remove-call! (engine-calls engine) session call)
      (remove-call! (engine-cancelling engine) session call))
    (touch! (engine-store engine) session))

  (define (calls-at-work? engine)
    (with-engine engine (> (hashtable-size (engine-calls engine)) 0)))

  ;; Whether RUN had nothing more to do and has left: no call is under way,
  ;; and NOTHING-NEW?, asked while nobody can wake the session, says so too.
  (define (leave! engine run nothing-new?)
    (with-engine engine
      (and (not (hashtable-contains? (engine-calls engine) (run-session run)))
           (nothing-new?)
           (begin (hashtable-delete! (engine-runs engine) (run-session run)) #t))))

  (define (cancel-model-call! engine session)
    (let ([canceller (with-engine engine
                       (let ([run (hashtable-ref (engine-runs engine) session #f)])
                         (and run (run-canceller run))))])
      (when canceller (cancel! canceller))))

  ;; When the cancel cannot be saved, what goes on is stopped all the same:
  ;; it can be what fills the disk.
  (define (stop-turn! engine session drafts-for)
    (guard (c [(disk-trouble? c)
               (cancel-model-call! engine session)
               (for-each (lambda (call) ((cdr call)))
                 (with-engine engine (hashtable-ref (engine-calls engine) session '())))
               (raise c)])
      (save-when! (engine-store engine) session drafts-for))
    (when (state-cancelled? (state-of engine session)) (cancel-model-call! engine session))
    (wake-session! engine session))

  (define (lock-for! engine session call key give-up?)
    (define me (cons session call))
    (define locks (engine-locks engine))
    (let loop ()
      (cond
        ;; A wait, so not undisturbed.
        [(with-mutex (engine-mutex engine)
           (let ([owner (hashtable-ref locks key #f)])
             (cond
               [(or (not owner) (equal? owner me)) (hashtable-set! locks key me) #t]
               [else
                (condition-wait (engine-changed engine) (engine-mutex engine) (deadline-after 100))
                #f])))
         #t]
        [(give-up?) #f]
        [else (loop)])))

  (define (hold-lock! engine session call key)
    (with-engine engine (hashtable-set! (engine-locks engine) key (cons session call))))

  (define (unlock-for! engine session call)
    (define me (cons session call))
    (define locks (engine-locks engine))
    (with-engine engine
      (vector-for-each
        (lambda (key) (when (equal? (hashtable-ref locks key #f) me) (hashtable-delete! locks key)))
        (hashtable-keys locks))
      (condition-broadcast (engine-changed engine))))

  ;; A client can give its whole environment, keys included.
  (define (settings-to-save engine settings)
    (map (lambda (s)
           (if (and (string=? (car s) "environment") (cdr s))
               (cons (car s) (without-keys (engine-registry engine) (cdr s)))
               s))
         settings))

  (define (session-environment state)
    (replace-fields (or (json-ref (state-created state) "environment") '())
      (or (state-setting state "environment") '())))

  ;; What a command prints is saved, and sent to a provider.
  (define (command-environment engine state)
    (without-keys (engine-registry engine)
      (replace-fields (environment-variables) (session-environment state))))

  (define hook-limit (make-parameter 10000))

  (define (hook-trouble name result)
    (case (car result)
      [(raised) (format "the hook ~s raised: ~a" name (condition-text (cadr result)))]
      [(left) (format "the hook ~s took longer than ~a ms" name (hook-limit))]
      [else (format "the hook ~s gave ~s" name (cadr result))]))

  (define (view-of engine session state)
    (make-session engine session (json-ref (state-created state) "folder"))))
