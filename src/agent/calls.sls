;;; One tool call, from the hooks that allow it to its saved result.
(library (agent calls)
  (export start-call! cancel-call! finish-call! offered-tools)
  (import (chezscheme) (ai) (agent json) (agent errors) (agent system) (agent apart) (agent live)
    (agent files) (agent storage) (agent state) (agent store) (agent registry) (agent engine)
    (agent sessions))

  (define cancel-grace 5000)

  ;; Not an error of the tool's: nobody waits for the call any more.
  (define-condition-type &call-ended &error make-call-ended call-ended?)
  (define (over? c)
    (or (call-ended? c) (and (session-error? c) (eq? (session-error-kind c) 'closed))))
  (define (end-here)
    (raise (condition (make-call-ended) (make-message-condition "the call has ended"))))

  (define (tool->json tool)
    (object (field "name" (agent-tool-name tool)) (field "description" (agent-tool-description tool))
      (field "parameters" (agent-tool-parameters tool))))

  ;; The agent's own, and those that clients have given this session, whatever
  ;; branch it is on.
  (define (offered-tools agent state)
    (append (map tool->json (registered-tools (agent-registry agent)))
      (apply append (map cdr (state-offered state)))))

  (define (tool-of agent state name)
    (let ([told (tool-named name (state-tools state))])
      (and told
           (if (json-ref told "client")
               ((agent-client-tool agent) told)
               (find-tool (agent-registry agent) name)))))

  ;; ---------------------------------------------------------------- what a call can ask for

  ;; (state . call), or #f once the call has its result.
  (define (current agent session id)
    (let* ([state (state-of agent session)] [c (find-call state id)])
      (and c (not (call-state-done? c)) (cons state c))))

  (define (ended-or-cancelled? agent session id)
    (let ([now (current agent session id)]) (or (not now) (state-cancelled? (car now)))))

  (define (the-call agent session state c services)
    (make-call (call-state-id c) (call-state-name c)
      (or (tool-call-arguments (call-state-part c)) '())
      (view-of agent session state) (session-environment state) services))

  ;; What a cancel is given needs none of the rest.
  (define (services-to-cancel agent session c)
    (define (none . arguments) (void))
    (make-services none none none none (lambda () #t)
      (lambda () (work-folder (agent-folder agent) session (call-state-id c)))))

  ;; The nth question of a call that is run again is the nth it asked.
  (define (asker agent session id)
    (define store (agent-store agent))
    (define asked 0)
    (lambda (question)
      (define nth asked)
      (set! asked (+ asked 1))
      (let loop ()
        (let ([version (version-of agent session)] [now (current agent session id)])
          (cond
            [(or (not now) (state-cancelled? (car now))) (end-here)]
            [(> (length (call-state-answers (cdr now))) nth)
             (list-ref (call-state-answers (cdr now)) nth)]
            [(state-setting (car now) "unattended") (error 'ask-user! "nobody is there to ask")]
            [(exists (lambda (r) (equal? (asked-call r) id)) (state-requests (car now)))
             (wait-store! store (lambda () (not (= version (session-version store session)))))
             (loop)]
            [else
             (agent-save! agent session (state-n (car now))
               (draft "request"
                 (object (field "call" id) (field "kind" "question") (field "question" question))))
             (loop)])))))

  ;; ---------------------------------------------------------------- running one

  ;; HOW: check, start or settle. All of it is on a thread of its own, unless
  ;; one is at it already.
  (define (start-call! agent session state c how)
    (define id (call-state-id c))
    (when (begin-call! agent session id)
      (start-thread
        (lambda ()
          (let ([outcome (outcome-of agent session state c how)])
            (when outcome (finish-call! agent session c outcome))))
        (lambda (c)
          (when (and c (not (session-gone? c))) (report id c))
          (end-call! agent session id)))))

  ;; The outcome, or #f when there is none to save: the user is asked first,
  ;; or the call has ended.
  (define (outcome-of agent session state c how)
    (define store (agent-store agent))
    (define id (call-state-id c))
    (define name (call-state-name c))
    (define folder (json-ref (state-created state) "folder"))
    (define told (tool-named name (state-tools state)))
    (define tool (tool-of agent state name))
    (define data (call-state-data c))
    (define intended? (eq? (call-state-status c) 'started))
    (define keys (call-state-locks c))
    (define (cancelled?) (ended-or-cancelled? agent session id))
    (define (lock! key)
      (unless (lock-for! agent session id key cancelled?) (end-here))
      (unless (member key keys) (set! keys (cons key keys))))
    (define (intend new)
      (unless
        (save-when! store session #t
          (lambda (s)
            (let ([c (find-call s id)])
              (and c (not (call-state-done? c)) (not (state-cancelled? s))
                   (list (draft "tool-started"
                           (object (field "call" id) (field "data" new)
                             (field "locks" (list->vector keys)))))))))
        (end-here))
      (set! data new)
      (set! intended? #t))
    (define (progress! text)
      (live-append! (agent-live agent) session id 'output name #f text)
      (touch! store session))
    (define call
      (the-call agent session state c
        (make-services intend lock! progress! (asker agent session id) cancelled?
          (lambda ()
            (let ([path (work-folder (agent-folder agent) session id)])
              (ensure-folder! path)
              path)))))
    (define (checked result)
      (unless (or (outcome? result) (eq? result 'not-started))
        (errorf name "the tool gave ~s, which is not an outcome" result))
      result)
    (define (settle)
      (if (and tool (agent-tool-settle tool))
          (guard (x [(over? x) (raise x)] [#t (unknown (condition-text x))])
            (checked ((agent-tool-settle tool) call data)))
          (unknown "The agent stopped while this ran, and nothing can tell what became of it.")))
    (define (start)
      (guard (x [(over? x) (raise x)]
                [intended?
                 (let ([outcome (settle)])
                   (if (eq? outcome 'not-started) (failed (condition-text x)) outcome))]
                [#t (failed (condition-text x))])
        (let ([outcome (checked ((agent-tool-start tool) call))])
          (if (outcome? outcome) outcome (errorf name "the tool gave no outcome")))))
    (define (settle-or-start)
      (let ([outcome (settle)])
        (cond
          [(outcome? outcome) outcome]
          [(cancelled?) (failed "This did not run.")]
          [else (start)])))
    (define (check-then-start)
      (let ([verdict (verdict-of agent call cancelled?)])
        (case (verdict-kind verdict)
          [(allow) (start)]
          [(deny) (make-outcome 'denied (verdict-text verdict))]
          [else
           (if (state-setting state "unattended")
               (make-outcome 'denied "This needs the user's approval, and nobody is there to ask.")
               (begin (ask-approval! agent session id (verdict-text verdict)) #f))])))
    (guard (x [(call-ended? x) #f])
      (let ([outcome
             (cond
               [(eq? how 'settle) (settle-or-start)]
               [(and told (json-ref told "client") (not (member told (offered-tools agent state))))
                (not-run "This tool changed after you were last told about it. Read its new description first.")]
               [(and (not tool) told (json-ref told "client"))
                (not-run "The client that has this tool is not connected.")]
               [(not tool) (not-run (format "There is no tool named ~s." name))]
               [(not (tool-call-arguments (call-state-part c)))
                (not-run "The arguments are not a JSON object.")]
               [(not (file-directory? folder))
                (not-run (format "The session's folder ~a is not there." folder))]
               [(eq? how 'start) (start)]
               [else (check-then-start)])])
        (and outcome (after-hooks agent call outcome)))))

  (define (verdict-of agent call cancelled?)
    (let loop ([hooks (registered-hooks (agent-registry agent) 'before-tool)])
      (if (null? hooks)
          allow
          (let* ([result (run-apart (hook-limit) cancelled? (lambda () ((cdar hooks) call)))]
                 [verdict (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(not (verdict? verdict)) (deny (hook-trouble (caar hooks) result))]
              [(eq? (verdict-kind verdict) 'allow) (loop (cdr hooks))]
              [else verdict])))))

  (define (ask-approval! agent session id question)
    (save-when! (agent-store agent) session #t
      (lambda (s)
        (let ([c (find-call s id)])
          (and c (eq? (call-state-status c) 'new) (not (state-cancelled? s))
               (list (draft "request"
                       (object (field "call" id) (field "kind" "approval")
                         (field "question" question)))))))))

  (define (after-hooks agent call outcome)
    (define (after hook outcome)
      (let* ([result (run-apart (hook-limit) (lambda () #f) (lambda () ((cdr hook) call outcome)))]
             [new (and (eq? (car result) 'returned) (outcome? (cadr result)) (cadr result))])
        (if new
            (make-outcome (outcome-kind outcome) (outcome-content new) (outcome-details new))
            (make-outcome (outcome-kind outcome)
              (format "[The output is withheld: ~a]" (hook-trouble (car hook) result))))))
    (if (memq (outcome-kind outcome) '(done failed))
        (fold-left (lambda (outcome hook) (after hook outcome)) outcome
          (registered-hooks (agent-registry agent) 'after-tool))
        outcome))

  ;; ---------------------------------------------------------------- the result

  ;; The first result that a call gets is the one it has.
  (define (finish-call! agent session c outcome)
    (define store (agent-store agent))
    (define id (call-state-id c))
    (define-values (whole media-files) (content->parts (outcome-content outcome)))
    (define-values (parts text-files) (bounded-parts (agent-folder agent) whole))
    (define child (child-id session id))
    (define spent
      (and (stored-session-exists? (storage store) child) (spent->json (state-of agent child))))
    (define (kind s)
      (if (and (state-cancelled? s) (not (eq? (outcome-kind outcome) 'done)))
          "cancelled"
          (symbol->string (outcome-kind outcome))))
    (define saved
      (save-when! store session #t
        (lambda (s)
          (let ([c (find-call s id)])
            (and c (not (call-state-done? c))
                 (list
                   (draft "tool-result"
                     (object (field "call" id) (field "name" (call-state-name c))
                       (field "outcome" (kind s)) (field "parts" parts)
                       (optional "details" (outcome-details outcome))
                       (optional "spent" spent))
                     #f (append media-files text-files))))))))
    (when saved
      (unlock-for! agent session id)
      (live-remove! (agent-live agent) session (lambda (p) (string=? (piece-key p) id)))
      (remove-work-folder! (agent-folder agent) session id)
      ((agent-result-saved agent) session id)
      ;; A tool that does not end when it is told to must not keep its session
      ;; at work.
      (end-call! agent session id)))

  (define (wait-for-end agent session id)
    (define store (agent-store agent))
    (define end (+ (monotonic-milliseconds) cancel-grace))
    (let loop ()
      (let ([version (version-of agent session)] [left (- end (monotonic-milliseconds))])
        (when (and (> left 0) (current agent session id))
          (wait-store! store (lambda () (not (= version (session-version store session)))) left)
          (loop)))))

  ;; Tells a started call to end, and saves a result for one that does not.
  (define (cancel-call! agent session state c)
    (define id (call-state-id c))
    (define tool (tool-of agent state (call-state-name c)))
    (when (begin-cancel! agent session id)
      (start-thread
        (lambda ()
          (when (and tool (agent-tool-cancel tool))
            ((agent-tool-cancel tool)
             (the-call agent session state c (services-to-cancel agent session c))
             (call-state-data c))))
        (lambda (x)
          (when (and x (not (session-gone? x))) (report id x))
          (guard (x [(session-gone? x) (void)])
            (wait-for-end agent session id)
            (finish-call! agent session c
              (make-outcome 'cancelled
                "The user stopped this. It did not end when it was told to, and may still be running."))))))))
