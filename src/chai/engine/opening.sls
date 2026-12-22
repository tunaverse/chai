(library (chai engine opening)
  (export start-engine! stop-engine!)
  (import (chezscheme) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine files) (chai engine state) (chai engine next-step) (chai engine events)
    (chai engine storage) (chai engine store) (chai engine registry) (chai engine core)
    (chai engine loop) (chai engine works))

  (define (last-end from boot)
    (define last-boot (stored-meta from "boot"))
    (cond
      [(not last-boot) "stop"]
      [(not (string=? last-boot boot)) "reboot"]
      [(equal? (stored-meta from "ended") "stop") "stop"]
      [else "crash"]))

  (define (readable? engine session)
    (guard (c [(session-error? c) #f])
      (state-of engine session)
      #t))

  ;; Before anything runs: a call that waits for a lock must not overtake one
  ;; that had it.
  (define (take-locks! engine session)
    (for-each
      (lambda (c)
        (when (eq? (call-state-status c) 'started)
          (for-each (lambda (key) (hold-lock! engine session (call-state-id c) key))
            (call-state-locks c))))
      (state-calls (state-of engine session))))

  (define (folder-list path) (if (file-directory? path) (directory-list path) '()))

  ;; Work that goes on keeps its folder. Of a session that cannot be read all
  ;; is kept, as its records can be put right.
  (define (remove-old-work! engine sessions unreadable)
    (define folder (engine-folder engine))
    (for-each
      (lambda (session)
        (cond
          [(member session sessions)
           (let* ([state (state-of engine session)]
                  [open (append (map call-state-id (open-calls state)) (map work-call (state-works state)))])
             (for-each
               (lambda (call) (unless (member call open) (remove-work-folder! folder session call)))
               (folder-list (work-folder folder session))))]
          [(not (member session unreadable)) (remove-work-folder! folder session)]))
      (folder-list (work-folder folder))))

  ;; That a session waits for its user is not the engine's fault, so a crash
  ;; then is not counted.
  (define (note-the-end! engine session after)
    (let ([state (state-of engine session)])
      (when (and (not (string=? after "stop")) (not (state-stopped? state))
                 (or (string=? after "reboot") (null? (append (state-questions state) (state-requests state)))))
        (engine-save! engine session #f (draft "resumed" (object (field "after" after)))))))

  ;; Gives the sessions to go on with, among them those at rest whose work
  ;; goes on. What this engine finds of the one before
  ;; is overwritten last, or a kill among these saves would have the next one
  ;; take a reboot for a crash.
  (define (take-over! engine)
    (define store (engine-store engine))
    (define boot (boot-id))
    (define after (last-end (storage store) boot))
    (let*-values ([(readable unreadable)
                   (partition (lambda (session) (readable? engine session))
                     (unfinished-sessions (storage store)))]
                  [(resting sessions) (partition (lambda (session) (idle? (state-of engine session))) readable)]
                  [(all) (append (filter (lambda (session) (works-left? engine session)) resting) sessions)])
      (for-each (lambda (session) (take-locks! engine session)) sessions)
      (remove-old-work! engine all unreadable)
      (for-each (lambda (session) (note-the-end! engine session after)) sessions)
      (set-meta-patiently! store "boot" boot)
      (set-meta-patiently! store "ended" "no")
      all))

  ;; #f when another engine has the folder. LOAD! fills the registry once this
  ;; one has it, and gives why no turn may run, or #f.
  (define (start-engine! folder registry load!)
    (let ([store (open-store folder)])
      (and store
           (let ([engine (new-engine folder registry store run-session!)])
             (registry-owner-set! registry engine)
             (keep-folder-while! store (lambda () (calls-at-work? engine)))
             (let ([sessions
                    (guard (c [#t (close-store! store) (raise c)])
                      (engine-problem-set! engine (load!))
                      (start-listening! engine)
                      (take-over! engine))])
               ;; Work has its locks before anything begins that could want
               ;; them.
               (for-each (lambda (session) (go-on-with-works! engine session)) sessions)
               (for-each (lambda (session) (wake-session! engine session)) sessions))
             engine))))

  (define cancel-patience 3000)

  ;; A session stops where the next engine takes it up. Replies have PATIENCE
  ;; milliseconds to finish, as each is paid for; one cut short is asked for
  ;; again. Calls are left as a crash would leave them.
  (define (stop-engine! engine patience)
    (define store (engine-store engine))
    (define (wait-for-sessions ms)
      (define end (+ (monotonic-milliseconds) ms))
      (let loop ()
        (unless (or (null? (busy-sessions engine)) (> (monotonic-milliseconds) end))
          (pause! 5)
          (loop))))
    (engine-stage-set! engine 'leaving)
    (for-each (lambda (session) (touch! store session)) (busy-sessions engine))
    (wait-for-sessions patience)
    (engine-stage-set! engine 'stopped)
    (for-each (lambda (session) (cancel-model-call! engine session)) (busy-sessions engine))
    (wait-for-sessions cancel-patience)
    ;; Not worth a wait for a full disk: the next engine takes it for a crash.
    (guard (c [(disk-trouble? c) (void)]) (set-meta! store "ended" "stop"))
    ;; What was saved before that has been told to the listeners by now.
    (stop-listening! engine)
    (close-store! store)))
