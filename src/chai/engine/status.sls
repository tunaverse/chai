(library (chai engine status)
  (export session-status failed-plugins-field activity-of make-watch (rename (watch-through watch-place)) watch-news! watch-due?)
  (import (chezscheme) (chai engine json) (chai engine errors) (chai engine live)
    (chai engine state) (chai engine next-step) (chai engine storage) (chai engine store)
    (chai engine tree) (chai engine registry) (chai engine core) (chai engine sessions)
    (only (chai engine calls) left-call?))

  (define (stopped-text state)
    (case (or (state-halted state) (state-held state))
      [(reboot) "the machine restarted"]
      [(import) "it was imported in the middle of a turn"]
      [(crashes) "Chai crashed twice on this session"]
      [(move) "the move failed, and what was sent meanwhile waits"]
      [else "the turn did not end well, and what was sent meanwhile waits"]))

  (define (requests state) (append (state-questions state) (state-requests state)))

  (define (pending->json p)
    (object (field "id" (pending-id p)) (pending-body p)))

  ;; Two values: idle, working or waiting, and why, or #f.
  (define (activity engine session state trouble)
    (define idle (idle? state))
    (define failure (session-trouble engine session))
    (define (waiting why) (values "waiting" why))
    ;; A project that does not load must not keep its sessions from being shown.
    (define (left? c) (guard (x [#t #f]) (left-call? engine session state c)))
    (cond
      [(and (engine-problem engine) (not idle)) (waiting (engine-problem engine))]
      [trouble (waiting (string-append "nothing can be saved: " trouble))]
      [(and failure (not idle)) (waiting (string-append "Chai failed on this session: " failure))]
      [(state-cancelled? state) (values "working" "stopping")]
      [(state-stopped? state) (waiting (stopped-text state))]
      [(and (state-unknown? state) (null? (next-step state)))
       (waiting "it is not known what became of a tool call")]
      [(pair? (requests state)) (waiting (asked-kind (car (requests state))))]
      [idle (values "idle" #f)]
      ;; With others at work it goes on, and waits only then.
      [(and (not (session-busy? engine session)) (find left? (open-calls state)))
       => (lambda (c)
            (waiting (format "a call of ~a is left as it is, as there is no such tool while a plugin has not loaded" (call-state-name c))))]
      [else
       (values "working"
         (cond
           [(state-moving state) "moving"]
           [(equal? (state-asking state) "summary") "compacting"]
           [(state-asking state) "replying"]
           [(state-retry-at state) "retrying"]
           [(pair? (open-calls state)) "tools"]
           [else #f]))]))

  (define (activity-of engine session)
    (activity engine session (state-of engine session) (store-trouble (engine-store engine))))

  (define (vector-of f entries) (list->vector (map f entries)))

  ;; Those of the user's own configuration, as a project's stop its sessions.
  (define (failed-plugins-field engine)
    (let ([failed (failed-plugins (engine-registry engine))])
      (if (null? failed)
          '()
          (field "failed-plugins"
            (vector-of (lambda (p) (object (field "name" (plugin-name p)) (field "problem" (plugin-problem p)))) failed)))))

  (define (session-status engine session)
    (define store (engine-store engine))
    (define (request->json r)
      (object (field "id" (asked-id r)) (asked-body r)))
    (define (call->json c)
      (object (field "id" (call-state-id c)) (field "name" (call-state-name c))
        (field "status" (symbol->string (call-state-status c)))))
    (define (status state)
      (define ended (state-ended state))
      ;; The defaults are not saved before the first request.
      (define registry (registry-to-show engine (state-folder state)))
      (define configured (configured-state engine state))
      (define settings (state-settings configured))
      (define-values (now why) (activity engine session state (store-trouble store)))
      (object (field "through" (state-n state)) (optional "end" (state-end state))
        (field "turn" (state-turn state)) (field "open" (state-open? state)) (field "activity" now)
        (optional "reason" why) (optional "failure" (state-failure state))
        (optional "retry-at" (state-retry-at state))
        (optional "last-turn" (and ended (without-fields ended '("turn" "waiting" "running"))))
        (field "queue" (vector-of pending->json (state-pending state)))
        (field "requests" (vector-of request->json (requests state)))
        (field "calls" (vector-of call->json (state-calls state)))
        (field "work" (vector-of work->json (state-works state)))
        (field "children" (list->vector (children engine session state)))
        (field "settings" (without-fields settings '("environment" "agent")))
        (optional "agent"
          (or (json-ref (or (state-agent configured) '()) "name") (json-ref settings "agent")
              (json-ref (default-settings registry) "agent")))
        (optional "usage" (state-usage state)) (optional "window" (state-window state)) (failed-plugins-field engine)
        (field "spent" (spent->json state))))
    (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'unreadable))
               (object (field "activity" "unreadable") (field "reason" (condition-text c)))])
      (status (state-of engine session))))

  (define (children engine session state)
    (define (of-call call child work)
      (map (lambda (id)
             (object (field "session" id) (field "call" call) (optional "work" work)
               (filter
                 (lambda (entry) (member (car entry) '("activity" "reason" "turn" "requests" "children")))
                 (session-status engine id))))
           (children-of-call engine session call child)))
    (append
      (apply append
        (map (lambda (c) (if (eq? (call-state-status c) 'started) (of-call (call-state-id c) (call-state-child c) #f) '()))
             (state-calls state)))
      (apply append (map (lambda (w) (of-call (work-call w) (work-child w) (work-name w))) (state-works state)))))

  ;; What a client has not been told yet is only a place in the records and
  ;; in the live text, so a slow one costs nothing.
  (define-record-type watch (nongenerative) (sealed #t)
    (fields engine session
            (mutable through)            ; the last record told
            (mutable seen)               ; the version of the session, and the store's trouble
            (mutable status)
            (mutable places))            ; (piece's key . place) ...
    (protocol
      (lambda (new) (lambda (engine session through) (new engine session through #f #f '())))))

  (define records-at-once 200)

  (define (seen-now w)
    (let ([store (engine-store (watch-engine w))])
      (cons* (session-version store (watch-session w)) (store-trouble store)
        (engine-problem (watch-engine w)))))

  ;; Whether watch-news! has anything to look for. The store's mutex is held.
  (define (watch-due? w) (not (equal? (watch-seen w) (seen-now w))))

  ;; Calls TELL with a kind and a value for each thing that is new: record,
  ;; state, live or deleted. False once the session is gone.
  (define (watch-news! w tell)
    (define engine (watch-engine w))
    (define session (watch-session w))
    (define store (engine-store engine))
    (define seen (with-store store (seen-now w)))
    ;; Read before the records, and no record after it is told, so that a
    ;; state never comes before the records it follows from.
    (define status
      (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'no-session)) #f])
        (session-status engine session)))
    (define through (json-ref status "through"))
    (define (tell-records!)
      (let* ([rows (stored-records (storage store) session (watch-through w) records-at-once)]
             [rows (if through (filter (lambda (row) (<= (stored-n row) through)) rows) rows)])
        (for-each
          (lambda (row)
            (tell 'record (record->json row))
            (watch-through-set! w (stored-n row)))
          rows)
        (when (= (length rows) records-at-once) (tell-records!))))
    (define (tell-state!)
      (unless (equal? status (watch-status w))
        (tell 'state status)
        (watch-status-set! w status)))
    (define (tell-live!)
      (define state (state-of engine session))
      ;; Neither before the record that the text belongs to, nor after the one
      ;; that holds it.
      (define (current? p)
        (if (piece-asked p)
            (and (state-asking state) (equal? (piece-asked p) (state-asked state))
                 (<= (state-asked-at state) (watch-through w)))
            (let ([c (find-call state (piece-key p))]) (and c (not (call-state-done? c))))))
      (define (tell-piece! p)
        (define place (cond [(assoc (piece-key p) (watch-places w)) => cdr] [else #f]))
        (let-values ([(text at) (piece-from (engine-live engine) p (or place 0))])
          (unless (and place (string=? text ""))
            (tell 'live
              (object (field "key" (piece-key p)) (field "kind" (symbol->string (piece-kind p)))
                (optional "name" (piece-name p)) (field "at" at) (field "text" text))))
          (cons (piece-key p) (+ at (string-length text)))))
      (watch-places-set! w
        (map tell-piece! (filter current? (live-pieces (engine-live engine) session)))))
    (watch-seen-set! w seen)
    (cond
      [(not status) (tell 'deleted session) #f]
      [else
       (tell-records!)
       (tell-state!)
       (when through (tell-live!))
       #t])))
