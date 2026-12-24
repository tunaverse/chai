(library (chai engine core)
  (export
    new-engine engine? engine-folder engine-registry engine-store engine-live engine-stage
    engine-stage-set! engine-presence engine-problem engine-problem-set!

    run-session run-failure run-timed run-timed-set! run-canceller-set! fail-run! make-under-way under-way-stop!
    under-way-to-background! under-way-stopped? begin-call! begin-work! put-in-background! end-call! find-under-way
    begin-cancel! forget-cancel! calls-at-work? leave!

    state-of version-of engine-save! wake-session! busy-sessions session-busy? session-trouble
    cancel-model-call! stop-turn!
    lock-for! unlock-for! hold-lock!

    registry-at registry-of registry-to-show
    settings-to-save with-configuration configured-state session-beginning new-session-settings session-environment command-environment view-of run-hook through-hooks hook-trouble
    announce! events-left? next-event event-heard! engine-tell-clients engine-tell-clients-set! hold-open! release!
    held-open?)
  (import (chezscheme) (only (process) environment-variables) (ai) (chai engine json)
    (chai engine errors) (chai engine system) (chai engine apart) (chai engine live)
    (chai engine presence) (chai engine state) (chai engine next-step) (chai engine store)
    (chai engine registry))

  (define-record-type (engine new-engine engine?) (nongenerative) (sealed #t)
    (fields folder registry store live presence
            work        ; does all there is to do in a run's session
            mutex       ; guards the tables below
            changed
            runs        ; session -> run, while its thread is alive
            troubles    ; session -> what its thread raised
            calls       ; session -> (call . under-way) ..., of those that threads
                        ; look after
            background  ; the same, of those that have their result and go on
            cancelling  ; session -> (call . #t) ..., of those that were told to end
            locks       ; key -> (session . call)
            (mutable events)         ; what listeners are to hear of, latest first
            (mutable holds)          ; how many plugins want this process to stay
            (mutable tell-clients)   ; tells every client of a plugin's event
            (mutable stage)          ; running, leaving or stopped
            (mutable problem))       ; why no turn may run, or #f
    (protocol
      (lambda (new)
        (lambda (folder registry store work)
          (new folder registry store (make-live) (make-presence) work (make-mutex) (make-condition)
            (string-table) (string-table) (string-table) (string-table) (string-table) (string-table) '() 0
            void 'running #f)))))

  (define (string-table) (make-hashtable string-hash string=?))

  (define-record-type run (nongenerative) (sealed #t)
    (fields session (mutable canceller)
            (mutable failure)     ; what a thread of its calls raised, or #f
            (mutable timed)))     ; the last turn whose time a thread keeps, or #f

  ;; stop!: has the tool end, as work that is stopped does. to-background!:
  ;; gets why, or #f, and what gives the drafts to save with it for the name of
  ;; the work, and gives that name, or #f when it cannot. stopped?: whether stop!
  ;; was called.
  (define-record-type under-way (nongenerative) (sealed #t) (fields stop! to-background! stopped?))

  (define-syntax with-engine
    (syntax-rules () [(_ engine body ...) (undisturbed (with-mutex (engine-mutex engine) body ...))]))

  ;; What counts for the sessions of a folder. Refused when a source cannot
  ;; tell, as a rule that forbids something could be what is missing.
  (define (registry-at engine folder)
    (define all (engine-registry engine))
    (define found
      (call-with-registry all
        (lambda ()
          (guard (c [(not (session-gone? c)) (refuse 'refused (condition-text c))])
            (apply append (map (lambda (source) (source (plain-path folder))) (reverse (registered-sources all))))))))
    (if (null? found) all (make-registry #f #f (append found (list all)) #f engine)))
  (define (registry-of engine state) (registry-at engine (state-folder state)))
  ;; For what only shows a session, which must not fail with it.
  (define (registry-to-show engine folder)
    (guard (c [#t (engine-registry engine)]) (registry-at engine folder)))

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
      (start-thread
        (lambda ()
          (call-with-registry (engine-registry engine) (lambda () ((engine-work engine) engine run))))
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
                          (let ([run (make-run session #f #f #f)])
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

  (define (begin-call! engine session call under-way)
    (with-engine engine (add-call! (engine-calls engine) session call under-way)))
  (define (begin-work! engine session call under-way)
    (with-engine engine (add-call! (engine-background engine) session call under-way)))
  ;; Its session need not wait for it any more.
  (define (put-in-background! engine session call)
    (with-engine engine
      (let ([entry (assoc call (hashtable-ref (engine-calls engine) session '()))])
        (when entry
          (remove-call! (engine-calls engine) session call)
          (add-call! (engine-background engine) session call (cdr entry)))))
    (touch! (engine-store engine) session))
  ;; #f when no thread looks after it.
  (define (find-under-way engine session call)
    (with-engine engine
      (cond
        [(or (assoc call (hashtable-ref (engine-calls engine) session '()))
             (assoc call (hashtable-ref (engine-background engine) session '())))
         => cdr]
        [else #f])))
  (define (begin-cancel! engine session call)
    (with-engine engine (add-call! (engine-cancelling engine) session call #t)))
  (define (forget-cancel! engine session call)
    (with-engine engine (remove-call! (engine-cancelling engine) session call)))
  (define (end-call! engine session call)
    (with-engine engine
      (remove-call! (engine-calls engine) session call)
      (remove-call! (engine-background engine) session call)
      (remove-call! (engine-cancelling engine) session call))
    (touch! (engine-store engine) session))

  (define (calls-at-work? engine)
    (with-engine engine
      (or (> (hashtable-size (engine-calls engine)) 0) (> (hashtable-size (engine-background engine)) 0))))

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
               (for-each
                 (lambda (call)
                   (start-thread (under-way-stop! (cdr call)) (lambda (c) (when (and c (not (session-gone? c))) (report (car call) c)))))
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

  (define (announce! engine event session body)
    (with-engine engine
      (engine-events-set! engine (cons (list event session body) (engine-events engine)))
      (condition-broadcast (engine-changed engine))))
  (define (events-left? engine) (with-engine engine (pair? (engine-events engine))))
  ;; The oldest, once there is one. It stays until it was heard.
  (define (next-event engine)
    (with-mutex (engine-mutex engine)
      (let loop ()
        (cond
          [(pair? (engine-events engine)) (car (last-pair (engine-events engine)))]
          [else (condition-wait (engine-changed engine) (engine-mutex engine)) (loop)]))))
  (define (event-heard! engine event)
    (with-engine engine (engine-events-set! engine (remq event (engine-events engine)))))

  (define (hold-open! engine) (with-engine engine (engine-holds-set! engine (+ (engine-holds engine) 1))))
  (define (release! engine) (with-engine engine (engine-holds-set! engine (- (engine-holds engine) 1))))
  (define (held-open? engine) (with-engine engine (> (engine-holds engine) 0)))

  ;; The first of the models that an agent names whose provider is there, that
  ;; of the session if it is among them.
  (define (settled-agent registry definition provider)
    (define (parted name)
      (let loop ([i 0])
        (cond
          [(= i (string-length name)) (cons provider name)]
          [(char=? (string-ref name i) #\/)
           (cons (substring name 0 i) (substring name (+ i 1) (string-length name)))]
          [else (loop (+ i 1))])))
    (define named (json-ref definition "model"))
    (define all (map parted (if (string? named) (list named) (items named))))
    (define able (filter (lambda (m) (and (car m) (find-provider registry (car m)))) all))
    (define chosen (or (assoc provider able) (and (pair? able) (car able))))
    (append (without-fields definition '("provider" "model"))
      (if chosen (object (field "provider" (car chosen)) (field "model" (cdr chosen))) '())))

  ;; As the session keeps them: an agent whole, so that it goes on when its
  ;; file is gone, and an environment without keys, as a client can give all
  ;; of its own.
  (define (settings-to-save registry settings provider)
    (map (lambda (s)
           (define value (cdr s))
           (cons (car s)
             (cond
               [(memq value '(#f null)) (if (string=? (car s) "agent") '() 'null)]
               [(string=? (car s) "environment") (without-keys registry value)]
               [(string=? (car s) "agent")
                (settled-agent registry (if (string? value) (find-agent registry value) value)
                  (or (json-ref settings "provider") provider (json-ref (default-settings registry) "provider")))]
               [else value])))
         settings))

  ;; STATE as it will be once its first request has taken the configuration. A
  ;; default can name an agent that is not there: the session is made all the
  ;; same, and the name is what there is to show.
  (define (with-configuration registry state)
    (let* ([configured (configured-settings registry)] [agent (json-ref configured "agent")])
      (define record
        (object (field "layer" "configured")
          (field "settings"
            (settings-to-save registry
              (if (and (string? agent) (not (find-agent registry agent))) (without-fields configured '("agent")) configured)
              #f))))
      (advance state (make-entry (+ (state-n state) 1) "" #f "settings" record 0) #f)))

  ;; For whoever looks before the first request: work can begin before that, and
  ;; the mode that the user has set must hold for it.
  (define (configured-state engine state)
    (if (pair? (state-configured state)) state (with-configuration (registry-to-show engine (state-folder state)) state)))

  ;; As clients are told them, with the agent by its name, as create takes it.
  (define (effective-settings registry state)
    (let* ([settings (without-fields (state-settings state) '("environment" "agent"))]
           [agent (or (json-ref (or (state-agent state) '()) "name") (json-ref (default-settings registry) "agent"))])
      (append settings (optional "agent" agent))))

  ;; The type and the body of each record that a session made in FOLDER with
  ;; SETTINGS begins with.
  (define (session-beginning engine folder settings environment)
    (let* ([folder (plain-path folder)] [registry (registry-at engine folder)])
      (unless (file-directory? folder) (error 'create-session! "there is no such folder" folder))
      (cons
        (cons "created" (object (field "folder" folder) (field "environment" (without-keys registry environment))))
        (if (null? settings)
            '()
            (list
              (cons "settings"
                (object (field "layer" "chosen") (field "settings" (settings-to-save registry settings #f)))))))))

  ;; What such a session would start with, which is not made.
  (define (new-session-settings engine folder settings)
    (let ([state
           (fold-left
             (lambda (state record)
               (advance state (make-entry (+ (state-n state) 1) "" #f (car record) (cdr record) 0) #f))
             empty-state (session-beginning engine folder settings '()))])
      (effective-settings (registry-to-show engine (state-folder state)) (configured-state engine state))))

  (define (session-environment state)
    (replace-fields (or (json-ref (state-created state) "environment") '())
      (or (session-setting state "environment") '())))

  ;; What a command prints is saved, and sent to a provider.
  (define (command-environment engine state)
    (without-keys (registry-of engine state)
      (replace-fields (environment-variables) (session-environment (configured-state engine state)))))

  ;; What run-apart gives.
  (define (run-hook engine hook stop? . arguments)
    (call-as-plugin (hook-home hook)
      (lambda ()
        (run-apart (hook-limit hook) stop? (lambda () (apply (hook-procedure hook) arguments))))))

  (define (hook-trouble hook result)
    (define which (format "the hook ~s~@[ of the plugin ~s~]" (hook-name hook) (hook-owner hook)))
    (case (ending-how result)
      [(raised) (format "~a raised: ~a" which (condition-text (ending-value result)))]
      [(left) (format "~a took longer than ~a s" which (/ (hook-limit hook) 1000.0))]
      [else (format "~a gave ~s" which (ending-value result))]))

  ;; Asks the hooks of POINT in turn, and gives what they make of VALUE.
  ;; ARGUMENTS gives what a hook gets, as a list, for the value so far. #f from
  ;; a hook leaves that. Something else that is VALID? goes to (USE SAID HOOK
  ;; VALUE NEXT); what is not, and a hook that raised or took too long, to
  ;; (FAILED TROUBLE HOOK VALUE NEXT). What these give is the end of it, unless
  ;; they give what NEXT gives, which asks the hooks that are left, with the
  ;; value that it gets.
  (define (through-hooks engine registry point stop? value arguments valid? use failed)
    (let loop ([hooks (registered-hooks registry point)] [value value])
      (if (null? hooks)
          value
          (let* ([hook (car hooks)] [result (apply run-hook engine hook stop? (arguments value))] [said (ending-value result)])
            (define (next value) (loop (cdr hooks) value))
            (cond
              [(and (eq? (ending-how result) 'returned) (not said)) (next value)]
              [(and (eq? (ending-how result) 'returned) (valid? said)) (use said hook value next)]
              [else (failed (hook-trouble hook result) hook value next)])))))

  (define (view-of engine session state) (make-session engine session (state-folder state))))
