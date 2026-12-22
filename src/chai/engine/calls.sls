(library (chai engine calls)
  (export start-call! cancel-call! finish-call! offered-tools)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine apart) (chai engine live) (chai engine files) (chai engine storage)
    (chai engine state) (chai engine store) (chai engine registry) (chai engine core)
    (chai engine patterns) (chai engine sessions) (chai engine client-tools))

  (define cancel-grace 5000)

  ;; Not an error of the tool's: nobody waits for the call any more.
  (define-condition-type &call-ended &error make-call-ended call-ended?)
  (define (over? c)
    (or (call-ended? c) (and (session-error? c) (eq? (session-error-kind c) 'closed))))
  (define (end-here)
    (raise (condition (make-call-ended) (make-message-condition "the call has ended"))))

  (define (tool->json tool)
    (object (field "name" (agent-tool-name tool)) (field "description" (agent-tool-description tool))
      (field "parameters" (agent-tool-parameters tool)) (agent-tool-traits tool)))

  ;; The engine's own, and those that clients have given this session, whatever
  ;; branch it is on. A plugin can have come to have a name since a client
  ;; offered it.
  (define (offered-tools engine session state)
    (define registry (registry-of engine state))
    (define wanted (state-setting state "tools"))
    (define unwanted (items (state-setting state "without-tools")))
    (define (named-by? patterns)
      (lambda (t) (exists (lambda (pattern) (matches? pattern (json-ref t "name"))) patterns)))
    (define all
      (append (map tool->json (registered-tools registry))
        (remp (lambda (t) (find-tool registry (json-ref t "name")))
          (apply append (map cdr (state-offered state))))))
    (define chosen (remp (named-by? unwanted) (if wanted (filter (named-by? (items wanted)) all) all)))
    (define (name-of t) (json-ref t "name"))
    ;; The names that the hooks leave. One that goes wrong is passed over: it
    ;; chooses what is offered, and not what may run.
    (define left
      (fold-left
        (lambda (names hook)
          (let* ([result (run-hook engine hook (lambda () #f) (view-of engine session state) names)]
                 [said (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(and (not said) (eq? (car result) 'returned)) names]
              [(and (list? said) (for-all string? said)) said]
              [else (report session (hook-trouble hook result)) names])))
        (map name-of chosen) (registered-hooks registry 'tools)))
    (filter (lambda (t) (member (name-of t) left)) chosen))

  (define (tool-of engine state name)
    (let ([told (tool-named name (state-tools state))])
      (and told
           (if (json-ref told "client")
               (client-tool engine told)
               (find-tool (registry-of engine state) name)))))

  ;; (state . call), or #f once the call has its result.
  (define (current engine session id)
    (let* ([state (state-of engine session)] [c (find-call state id)])
      (and c (not (call-state-done? c)) (cons state c))))

  (define (unfinished? engine session id)
    (guard (c [(session-error? c) #f]) (and (current engine session id) #t)))

  (define (as-it-was? engine session c)
    (let ([now (current engine session (call-state-id c))])
      (and now (eq? (call-state-status (cdr now)) (call-state-status c)))))

  (define (ended-or-cancelled? engine session id)
    (let ([now (current engine session id)]) (or (not now) (state-cancelled? (car now)))))

  (define (the-call engine session state c services)
    (define name (call-state-name c))
    (define told (tool-named name (state-tools state)))
    (define tool (and told (not (json-ref told "client")) (find-tool (registry-of engine state) name)))
    (make-call (call-state-id c) name (or (call-state-arguments c) '()) (view-of engine session state)
      (command-environment engine state) (if tool (agent-tool-traits tool) (or told '())) services))

  ;; The nth question of a call that is run again is the nth it asked.
  (define (asker engine session id)
    (define store (engine-store engine))
    (define asked 0)
    (lambda (questions)
      (define nth asked)
      (set! asked (+ asked 1))
      (let loop ()
        (let ([version (version-of engine session)] [now (current engine session id)])
          (cond
            [(or (not now) (state-cancelled? (car now))) (end-here)]
            [(> (length (call-state-answers (cdr now))) nth)
             (list-ref (call-state-answers (cdr now)) nth)]
            [(state-setting (car now) "unattended") (error 'ask-user! "nobody is there to ask")]
            [(exists (lambda (r) (equal? (asked-call r) id)) (state-requests (car now)))
             (wait-store! store (lambda () (not (= version (session-version store session)))))
             (loop)]
            [else
             (engine-save! engine session (state-n (car now))
               (draft "request"
                 (object (field "call" id) (field "kind" "question") (field "questions" questions))))
             (loop)])))))

  ;; A call that a thread looks after.
  (define-record-type attempt (nongenerative) (sealed #t)
    (fields engine session id tool (mutable locks)
            (mutable intent)     ; a list of what the tool gave intend!, or #f
            (mutable changed)    ; the arguments that hooks put in place of the model's, or #f
            (mutable rule)))     ; the one that let it through, or #f

  ;; What the first record of a call says besides.
  (define (first-said a) (object (optional "arguments" (attempt-changed a)) (optional "rule" (attempt-rule a))))

  (define (attempt-cancelled? a)
    (define engine (attempt-engine a))
    ;; The next engine finds out what became of the call.
    (when (eq? (engine-stage engine) 'stopped) (refuse 'closed "Chai is closed"))
    (ended-or-cancelled? engine (attempt-session a) (attempt-id a)))

  (define (take-lock! a key)
    (unless
      (lock-for! (attempt-engine a) (attempt-session a) (attempt-id a) key
        (lambda () (attempt-cancelled? a)))
      (end-here))
    (unless (member key (attempt-locks a)) (attempt-locks-set! a (cons key (attempt-locks a)))))

  (define (save-intent! a data)
    (define id (attempt-id a))
    (unless
      (save-when-patiently! (engine-store (attempt-engine a)) (attempt-session a)
        (lambda (s)
          (let ([c (find-call s id)])
            (and c (not (call-state-done? c)) (not (state-cancelled? s))
                 (list (draft "tool-started"
                         (object (field "call" id) (field "data" data)
                           (field "locks" (list->vector (attempt-locks a))) (first-said a))))))))
      (end-here))
    (attempt-intent-set! a (list data)))

  (define (services-for a)
    (define engine (attempt-engine a))
    (define session (attempt-session a))
    (define id (attempt-id a))
    (make-services (lambda (data) (save-intent! a data)) (lambda (key) (take-lock! a key))
      (lambda (text)
        (live-append! (engine-live engine) session id 'output (agent-tool-name (attempt-tool a)) #f text)
        (touch! (engine-store engine) session))
      (asker engine session id) (lambda () (attempt-cancelled? a))
      (lambda ()
        (let ([path (work-folder (engine-folder engine) session id)])
          (ensure-folder! path)
          path))
      (lambda (call words)
        (in-environments (registry-of engine (state-of engine session)) call words))))

  ;; What a tool registers while it runs goes where the tool itself is.
  (define (at-home tool thunk)
    (if (agent-tool-home tool) (call-with-registry (agent-tool-home tool) thunk) (thunk)))

  (define (checked a result)
    (unless (or (outcome? result) (eq? result 'not-started))
      (errorf (agent-tool-name (attempt-tool a)) "the tool gave ~s, which is not an outcome" result))
    result)

  (define (settle a call)
    (define tool (attempt-tool a))
    (if (and tool (agent-tool-settle tool))
        (guard (x [(over? x) (raise x)] [#t (unknown (condition-text x))])
          (checked a (at-home tool (lambda () ((agent-tool-settle tool) call (car (attempt-intent a)))))))
        (unknown "Chai stopped while this ran, and nothing can tell what became of it.")))

  (define (start a call)
    (guard (x [(over? x) (raise x)]
              [(attempt-intent a)
               (let ([outcome (settle a call)])
                 (if (eq? outcome 'not-started) (failed (condition-text x)) outcome))]
              [#t (failed (condition-text x))])
      (let ([outcome (checked a (at-home (attempt-tool a) (lambda () ((agent-tool-start (attempt-tool a)) call))))])
        (if (outcome? outcome)
            outcome
            (errorf (agent-tool-name (attempt-tool a)) "the tool gave no outcome")))))

  (define (settle-or-start a call)
    (let ([outcome (settle a call)])
      (cond
        [(outcome? outcome) outcome]
        [(attempt-cancelled? a) (failed "This did not run.")]
        [else (start a call)])))

  ;; What the hooks make of the arguments, or a verdict when one goes wrong.
  (define (changed-by-hooks engine registry call stop?)
    (let loop ([hooks (registered-hooks registry 'call-arguments)] [call call] [changed #f])
      (if (null? hooks)
          changed
          (let* ([result (run-hook engine (car hooks) stop? call)]
                 [new (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(and (not new) (eq? (car result) 'returned)) (loop (cdr hooks) call changed)]
              [(arguments? new) (loop (cdr hooks) (call-with-arguments call new) new)]
              [else (deny (hook-trouble (car hooks) result))])))))
  (define (arguments? x)
    (and (list? x) (for-all (lambda (e) (and (pair? e) (string? (car e)))) x)
         (guard (c [(json-error? c) #f]) (json->string x) #t)))

  ;; #f when the user is asked first. What runs is what was judged, so the
  ;; arguments are changed before.
  (define (check-then-start a registry given unattended?)
    (let* ([engine (attempt-engine a)] [stop? (lambda () (attempt-cancelled? a))]
           [changed (changed-by-hooks engine registry given stop?)]
           [call (if (pair? changed) (call-with-arguments given changed) given)]
           [verdict (if (verdict? changed) changed (verdict-of engine registry call stop?))])
      (when (pair? changed) (attempt-changed-set! a changed))
      (case (verdict-kind verdict)
        [(allow)
         (attempt-rule-set! a (json-ref (verdict-details verdict) "rule"))
         (start a call)]
        [(deny) (make-outcome 'denied (verdict-text verdict))]
        [else
         (cond
           [unattended?
            (make-outcome 'denied "This needs the user's approval, and nobody is there to ask.")]
           [else
            (ask-approval! a verdict)
            #f])])))

  ;; #f when there is none yet, or nobody waits for it any more.
  (define (outcome-of engine session state c how)
    (define name (call-state-name c))
    (define folder (state-folder state))
    (define told (tool-named name (state-tools state)))
    (define a
      (make-attempt engine session (call-state-id c) (tool-of engine state name) (call-state-locks c)
        (and (eq? (call-state-status c) 'started) (list (call-state-data c))) #f #f))
    (define call (the-call engine session state c (services-for a)))
    (guard (x [(call-ended? x) #f])
      (let ([outcome
             (cond
               [(eq? how 'settle) (settle-or-start a call)]
               [(and told (json-ref told "client") (not (member told (offered-tools engine session state))))
                (not-run "This tool changed after you were last told about it. Read its new description first.")]
               [(not (attempt-tool a)) (not-run (format "There is no tool named ~s." name))]
               [(not (call-state-arguments c))
                (not-run "The arguments are not a JSON object.")]
               [(not (file-directory? folder))
                (not-run (format "The session's folder ~a is not there." folder))]
               [(eq? how 'start) (start a call)]
               [else
                (check-then-start a (registry-of engine state) call (state-setting state "unattended"))])])
        (and outcome (cons (after-hooks engine (registry-of engine state) call outcome) (first-said a))))))

  (define (tell-tool-to-end engine session c)
    (let* ([state (state-of engine session)] [tool (tool-of engine state (call-state-name c))])
      (define (none . arguments) (void))
      (when (and tool (agent-tool-cancel tool))
        (at-home tool
          (lambda ()
            ((agent-tool-cancel tool)
             (the-call engine session state c
               (make-services none none none none (lambda () #t)
                 (lambda () (work-folder (engine-folder engine) session (call-state-id c))) none))
             (call-state-data c)))))))

  (define (trouble? c) (and c (not (session-gone? c))))

  ;; HOW: check, start or settle. All of it is on a thread of its own, unless
  ;; one is at it already. That one may have ended since STATE was read, and
  ;; the call's locks be another's by now.
  (define (start-call! engine session state c how)
    (define id (call-state-id c))
    (define (stop!)
      (start-thread
        (lambda ()
          (let ([now (current engine session id)])
            (when (and now (eq? (call-state-status (cdr now)) 'started))
              (tell-tool-to-end engine session (cdr now)))))
        (lambda (x) (when (trouble? x) (report id x)))))
    (when (begin-call! engine session id stop!)
      (start-thread
        (lambda ()
          (when (as-it-was? engine session c)
            (let ([result (outcome-of engine session state c how)])
              (when result (finish-call! engine session c (car result) (cdr result))))))
        (lambda (x)
          ;; The loop would find the call without a result, and start it again.
          (when (trouble? x)
            (unless (and (unfinished? engine session id) (fail-run! engine session x)) (report id x)))
          (end-call! engine session id)))))

  ;; Each hook is told what those before it came to, or #f. No later one can
  ;; lift a refusal, but it can answer a question.
  (define (verdict-of engine registry call cancelled?)
    (let loop ([hooks (registered-hooks registry 'call)] [judged #f])
      (if (null? hooks)
          (or judged allow)
          (let* ([result (run-hook engine (car hooks) cancelled? call judged)]
                 [said (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(and (not said) (eq? (car result) 'returned)) (loop (cdr hooks) judged)]
              [(not (verdict? said)) (deny (hook-trouble (car hooks) result))]
              [(eq? (verdict-kind said) 'deny) said]
              [(and judged (eq? (verdict-kind said) 'allow) (eq? (verdict-kind judged) 'allow))
               (loop (cdr hooks) judged)]
              [else (loop (cdr hooks) said)])))))

  (define (ask-approval! a verdict)
    (define id (attempt-id a))
    (save-when-patiently! (engine-store (attempt-engine a)) (attempt-session a)
      (lambda (s)
        (let ([c (find-call s id)])
          (and c (eq? (call-state-status c) 'new) (not (state-cancelled? s))
               (list (draft "request"
                       (object (field "call" id) (field "kind" "approval")
                         (field "text" (verdict-text verdict)) (verdict-details verdict)
                         (optional "arguments" (attempt-changed a))))))))))

  (define (after-hooks engine registry call outcome)
    (define (after hook outcome)
      (let* ([result (run-hook engine hook (lambda () #f) call outcome)]
             [new (and (eq? (car result) 'returned) (outcome? (cadr result)) (cadr result))]
             [content
              (if new (outcome-content new) (format "[The output is withheld: ~a]" (hook-trouble hook result)))]
             [changed (make-outcome (outcome-kind outcome) content (and new (outcome-details new)))])
        (if (outcome-ends-turn? (or new outcome)) (ending-turn changed) changed)))
    (if (memq (outcome-kind outcome) '(done failed))
        (fold-left (lambda (outcome hook) (after hook outcome)) outcome
          (registered-hooks registry 'result))
        outcome))

  ;; The first result that a call gets is the one it has. FIRST is what
  ;; first-said gives.
  (define (finish-call! engine session c outcome first)
    (define store (engine-store engine))
    (define id (call-state-id c))
    (define-values (whole media-files) (content->parts (outcome-content outcome)))
    (define-values (parts text-files) (bounded-parts (engine-folder engine) whole))
    (define child (child-id session id))
    (define spent
      (and (stored-session-exists? (storage store) child)
           (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'unreadable)) #f])
             (spent->json (state-of engine child)))))
    (define (kind s)
      (if (and (state-cancelled? s) (not (eq? (outcome-kind outcome) 'done)))
          "cancelled"
          (symbol->string (outcome-kind outcome))))
    (define saved
      (save-when-patiently! store session
        (lambda (s)
          (let ([c (find-call s id)])
            (and c (not (call-state-done? c))
                 (list
                   (draft "tool-result"
                     (object (field "call" id) (field "name" (call-state-name c))
                       (field "outcome" (kind s)) (field "parts" parts)
                       (optional "details" (outcome-details outcome)) first
                       (if (outcome-ends-turn? outcome) (field "ends-turn" #t) '())
                       (optional "spent" spent))
                     #f (append media-files text-files))))))))
    (when saved
      (unlock-for! engine session id)
      (live-remove! (engine-live engine) session (lambda (p) (string=? (piece-key p) id)))
      (remove-work-folder! (engine-folder engine) session id)
      (tell-result-saved! engine session id)
      ;; A tool that does not end when it is told to must not keep its session
      ;; at work.
      (end-call! engine session id)))

  (define (wait-for-end engine session id)
    (define store (engine-store engine))
    (define end (+ (monotonic-milliseconds) cancel-grace))
    (let loop ()
      (let ([version (version-of engine session)] [left (- end (monotonic-milliseconds))])
        (when (and (> left 0) (current engine session id))
          (wait-store! store (lambda () (not (= version (session-version store session)))) left)
          (loop)))))

  (define (cancel-call! engine session c)
    (define id (call-state-id c))
    (define begun? #f)
    (when (begin-cancel! engine session id)
      (start-thread
        (lambda ()
          (set! begun? #t)
          (when (as-it-was? engine session c) (tell-tool-to-end engine session c)))
        (lambda (x)
          (cond
            [begun?
             (when (trouble? x) (report id x))
             (guard (x [(session-gone? x) (void)])
               (wait-for-end engine session id)
               (finish-call! engine session c
                 (make-outcome 'cancelled
                   "The user stopped this. It did not end when it was told to, and may still be running.")
                 '()))]
            [else
             (forget-cancel! engine session id)
             (fail-run! engine session x)]))))))
