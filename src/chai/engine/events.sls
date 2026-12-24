;;; Listeners hear of what has been saved, in its order, on one thread of the
;;; engine's, so that none can hold a session up. What a kill leaves unheard
;;; is not told again.
(library (chai engine events)
  (export start-listening! stop-listening!)
  (import (chezscheme) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine apart) (chai engine state) (chai engine store) (chai engine registry)
    (chai engine core) (only (chai engine sessions) finished?))

  ;; BEFORE and AFTER are the states around the record, #f for a session that
  ;; is not there.
  (define (announce-saved! engine session type body before after)
    (define view (make-session engine session (state-folder (or after before))))
    (define (tell event) (announce! engine event view body))
    (define child? (and (state-parent (or after before)) #t))
    (define (done? state) (or (not state) (finished? state)))
    (when (and after (state-open? after) (not (and before (state-open? before)))) (tell 'turn-begun))
    (case type
      [("created") (tell 'session-created) (when child? (tell 'subagent-begun))]
      [("forked") (tell 'forked) (when child? (tell 'subagent-begun))]
      [("deleted") (tell 'session-deleted)]
      [("moved") (tell 'moved)]
      [("settings")
       (tell 'settings-changed)
       (when (eq? (json-ref body "settings" "archived") #t) (tell 'session-archived))]
      [("turn-ended") (tell 'turn-ended)]
      [("tool-started") (tell 'call-begun)]
      [("tool-result")
       (tell 'call-ended)
       (when (equal? (json-ref body "outcome") "running") (tell 'work-begun))]
      [("work-begun") (tell 'work-begun)]
      [("work-ended") (tell 'work-ended)]
      [else (void)])
    (when (and child? after (done? after) (not (done? before))) (tell 'subagent-ended)))

  (define (hear! engine event)
    (for-each
      (lambda (hook)
        (let ([result
               (run-hook engine hook (lambda () #f) (cadr event) (caddr event))])
          (unless (eq? (ending-how result) 'returned) (report (car event) (hook-trouble hook result)))))
      (registered-listeners
        (if (cadr event) (registry-to-show engine (session-folder (cadr event))) (engine-registry engine))
        (car event))))

  (define (start-listening! engine)
    (tell-of-saves! (engine-store engine)
      (lambda (saved) (apply announce-saved! engine saved)))
    (start-thread
      (lambda ()
        (let loop ()
          (let ([event (next-event engine)])
            (hear! engine event)
            (event-heard! engine event)
            (unless (eq? (car event) 'closing) (loop)))))
      (lambda (c) (when c (report 'listeners c))))
    (announce! engine 'started #f '()))

  (define patience 5000)

  ;; Each has had what came before, unless it takes too long.
  (define (stop-listening! engine)
    (define end (+ (monotonic-milliseconds) patience))
    (announce! engine 'closing #f '())
    (let loop ()
      (when (and (events-left? engine) (< (monotonic-milliseconds) end))
        (pause! 5)
        (loop)))))
