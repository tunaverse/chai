(library (chai engine errors)
  (export session-error? session-error-kind session-gone? refuse condition-text text-without-values report)
  (import (chezscheme))

  ;; kind: no-session, working, out-of-date, refused, unreadable or closed.
  (define-condition-type &session-error &error make-session-error session-error?
    (kind session-error-kind))

  ;; What a thread finds when its session was deleted or the engine closed
  ;; meanwhile, which nobody need hear of.
  (define (session-gone? c)
    (and (session-error? c) (memq (session-error-kind c) '(no-session closed)) #t))

  (define (refuse kind message . irritants)
    (raise
      (condition (make-session-error kind) (make-message-condition message)
        (make-irritants-condition irritants))))

  (define (without-prefix text prefixes)
    (cond
      [(null? prefixes) text]
      [(let ([n (string-length (car prefixes))])
         (and (>= (string-length text) n) (string=? (substring text 0 n) (car prefixes)) n))
       => (lambda (n) (substring text n (string-length text)))]
      [else (without-prefix text (cdr prefixes))]))

  ;; For a user or a model to read. Chez's own words, which name irritants
  ;; irritants, are kept for what Chez formats itself.
  (define (condition-text c)
    (cond
      [(not (condition? c)) (format "~s was raised" c)]
      [(and (message-condition? c) (not (format-condition? c)))
       (format "~@[~a: ~]~a~{: ~a~}" (and (who-condition? c) (condition-who c)) (condition-message c)
         (if (irritants-condition? c) (condition-irritants c) '()))]
      [else
       (without-prefix (call-with-string-output-port (lambda (out) (display-condition c out)))
         '("Exception: " "Exception in "))]))

  ;; For what can fail with a secret at hand: the values that a condition has,
  ;; and Chez's own message, which shows them, can be one.
  (define (text-without-values c)
    (cond
      [(and (message-condition? c) (not (format-condition? c))) (condition-message c)]
      [(and (who-condition? c) (condition-who c)) => (lambda (who) (format "an error in ~a" who))]
      [else "an error without a message"]))

  ;; The log can be on the disk that has just filled up.
  (define (report who trouble)
    (guard (x [#t (void)])
      (let ([out (console-error-port)])
        (guard (x [#t (clear-output-port out)])
          (fprintf out "~a: ~a\n" who (if (string? trouble) trouble (condition-text trouble)))
          (flush-output-port out))))))
