;;; What a client is told of a session, beside its records.
(library (agent status)
  (export session-status activity-of watch? make-watch watch-news! watch-due? pending->json)
  (import (chezscheme) (agent json) (agent errors) (agent live) (agent state) (agent storage)
    (agent store) (agent tree) (agent registry) (agent engine) (agent sessions))

  (define (held-text held)
    (case held
      [(reboot) "the machine restarted"]
      [(crashes) "the agent crashed twice on this session"]
      [(move) "the move failed, and what was sent meanwhile waits"]
      [else "the turn did not end well, and what was sent meanwhile waits"]))

  (define (pending->json p)
    (object (field "id" (pending-id p)) (field "parts" (pending-parts p))
      (field "mode" (pending-mode p)) (field "author" (pending-author p))))

  ;; Two values: idle, working or waiting, and why, or #f.
  (define (activity agent session state trouble)
    (define idle (idle? state))
    (define failure (session-trouble agent session))
    (define (waiting why) (values "waiting" why))
    (cond
      [(and (agent-problem agent) (not idle)) (waiting (agent-problem agent))]
      [trouble (waiting (string-append "nothing can be saved: " trouble))]
      [(and failure (not idle)) (waiting (string-append "the agent failed on this session: " failure))]
      [(state-cancelled? state) (values "working" "stopping")]
      [(state-held state) (waiting (held-text (state-held state)))]
      [(and (state-unknown? state) (null? (next-step state)))
       (waiting "it is not known what became of a tool call")]
      [(pair? (state-requests state)) (waiting (asked-kind (car (state-requests state))))]
      [idle (values "idle" #f)]
      [else
       (values "working"
         (cond
           [(state-moving state) "moving"]
           [(equal? (state-asking state) "summary") "compacting"]
           [(state-asking state) "replying"]
           [(state-retry-at state) "retrying"]
           [(pair? (open-calls state)) "tools"]
           [else #f]))]))

  (define (activity-of agent session)
    (activity agent session (state-of agent session) (store-trouble (agent-store agent))))

  (define (vector-of f entries) (list->vector (map f entries)))

  (define (session-status agent session)
    (define store (agent-store agent))
    (define (request->json r)
      (object (field "id" (asked-id r)) (field "call" (asked-call r)) (field "kind" (asked-kind r))
        (field "question" (asked-question r))))
    (define (call->json c)
      (object (field "id" (call-state-id c)) (field "name" (call-state-name c))
        (field "status" (symbol->string (call-state-status c)))))
    (define (status state)
      (define ended (state-ended state))
      ;; The defaults are not saved before the first request.
      (define settings
        (if (state-context state)
            (state-settings state)
            (replace-fields (default-settings (agent-registry agent)) (state-settings state))))
      (define-values (now why) (activity agent session state (store-trouble store)))
      (object (field "through" (state-n state)) (optional "end" (state-end state))
        (field "turn" (state-turn state)) (field "open" (state-open? state)) (field "activity" now)
        (optional "reason" why) (optional "failure" (state-failure state))
        (optional "retry-at" (state-retry-at state))
        (optional "last-turn" (and ended (without-fields ended '("turn" "waiting"))))
        (field "queue" (vector-of pending->json (state-pending state)))
        (field "requests" (vector-of request->json (state-requests state)))
        (field "calls" (vector-of call->json (state-calls state)))
        (field "children" (list->vector (children agent session state)))
        (field "settings" (without-fields settings '("environment")))
        (optional "usage" (state-usage state))
        (field "spent" (spent->json state))))
    (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'unreadable))
               (object (field "activity" "unreadable") (field "reason" (condition-text c)))])
      (status (state-of agent session))))

  ;; What the subagents of the calls that run are doing.
  (define (children agent session state)
    (define (child c)
      (let ([id (child-id session (call-state-id c))])
        (if (and (eq? (call-state-status c) 'started)
                 (stored-session-exists? (storage (agent-store agent)) id))
            (let ([status (session-status agent id)])
              (list
                (object (field "session" id) (field "call" (call-state-id c))
                  (filter
                    (lambda (entry)
                      (member (car entry) '("activity" "reason" "turn" "requests" "children")))
                    status))))
            '())))
    (apply append (map child (state-calls state))))

  ;; ---------------------------------------------------------------- watching

  ;; What a client has not been told yet is only a place in the records and
  ;; in the live text, so a slow one costs nothing.
  (define-record-type watch (nongenerative) (sealed #t)
    (fields agent session
            (mutable through)            ; the last record told
            (mutable seen)               ; the version of the session, and the store's trouble
            (mutable status)
            (mutable places))            ; (piece's key . place) ...
    (protocol
      (lambda (new) (lambda (agent session through) (new agent session through #f #f '())))))

  (define records-at-once 200)

  (define (seen-now w)
    (let ([store (agent-store (watch-agent w))])
      (cons* (session-version store (watch-session w)) (store-trouble store)
        (agent-problem (watch-agent w)))))

  ;; Whether watch-news! has anything to look for. The store's mutex is held.
  (define (watch-due? w) (not (equal? (watch-seen w) (seen-now w))))

  ;; Calls TELL with a kind and a value for each thing that is new: record,
  ;; state, live or deleted. False once the session is gone.
  (define (watch-news! w tell)
    (define agent (watch-agent w))
    (define session (watch-session w))
    (define store (agent-store agent))
    (define seen (with-store store (seen-now w)))
    ;; Read before the records, and no record after it is told, so that a
    ;; state never comes before the records it follows from.
    (define status
      (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'no-session)) #f])
        (session-status agent session)))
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
      (define state (state-of agent session))
      ;; Neither before the record that the text belongs to, nor after the one
      ;; that holds it.
      (define (current? p)
        (if (piece-asked p)
            (and (state-asking state) (equal? (piece-asked p) (state-asked state))
                 (<= (state-asked-at state) (watch-through w)))
            (let ([c (find-call state (piece-key p))]) (and c (not (call-state-done? c))))))
      (define (tell-piece! p)
        (define place (cond [(assoc (piece-key p) (watch-places w)) => cdr] [else #f]))
        (let-values ([(text at) (piece-from (agent-live agent) p (or place 0))])
          (unless (and place (string=? text ""))
            (tell 'live
              (object (field "key" (piece-key p)) (field "kind" (symbol->string (piece-kind p)))
                (optional "name" (piece-name p)) (field "at" at) (field "text" text))))
          (cons (piece-key p) (+ at (string-length text)))))
      (watch-places-set! w
        (map tell-piece! (filter current? (live-pieces (agent-live agent) session)))))
    (watch-seen-set! w seen)
    (cond
      [(not status) (tell 'deleted session) #f]
      [else
       (tell-records!)
       (tell-state!)
       (when through (tell-live!))
       #t])))
