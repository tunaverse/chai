(library (agent errors)
  (export session-error? session-error-kind session-gone? refuse condition-text report)
  (import (chezscheme))

  ;; kind: no-session, working, out-of-date, unreadable or closed.
  (define-condition-type &session-error &error make-session-error session-error?
    (kind session-error-kind))

  ;; What a thread finds when its session was deleted or the agent closed
  ;; meanwhile, which nobody need hear of.
  (define (session-gone? c)
    (and (session-error? c) (memq (session-error-kind c) '(no-session closed)) #t))

  (define (refuse kind message . irritants)
    (raise
      (condition (make-session-error kind) (make-message-condition message)
        (make-irritants-condition irritants))))

  (define (condition-text c)
    (if (condition? c)
        (call-with-string-output-port (lambda (out) (display-condition c out)))
        (format "~s was raised" c)))

  ;; TROUBLE is a condition or a string. The log can be on the disk that has just filled up.
  (define (report who trouble)
    (guard (x [#t (void)])
      (let ([out (console-error-port)])
        (guard (x [#t (clear-output-port out)])
          (fprintf out "~a: ~a\n" who (if (string? trouble) trouble (condition-text trouble)))
          (flush-output-port out))))))
