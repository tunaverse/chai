(library (sessions conditions)
  (export condition-text without-header-values hold-raise held-value
    make-signed-out signed-out? signed-out-vendor signed-out-account)
  (import (chezscheme) (only (kernel) cancelled?))

  ;; What fails for want of a sign-in names it, so that the record of the failure can.
  (define-condition-type &signed-out &error make-signed-out signed-out?
    (vendor signed-out-vendor) (account signed-out-account))

  ;; chez-libcurl, when it refuses headers, puts all of them in what it raises, and one of them can hold a key.
  (define (without-header-values c)
    "C, or in its place a condition without the headers that C holds."
    (if (and (message-condition? c) (who-condition? c) (irritants-condition? c)
             (member (condition-message c)
               '("~s is not a list of header names and values"
                  "~s gives a Content-Length, which only a port body may, as a decimal number")))
        (condition (make-assertion-violation) (make-who-condition (condition-who c))
          (make-message-condition "the headers cannot be sent; they are not shown, as one may hold a key"))
        c))

  (define (condition-text raised)
    "What a condition says, without Chez's words around it."
    (let ([c (without-header-values raised)])
      (cond
        [(message-condition? c)
         (let ([irritants (if (irritants-condition? c) (condition-irritants c) '())]
               [who (if (who-condition? c) (format "~a: " (condition-who c)) "")])
           (string-append who
             (if (format-condition? c)
                 (apply format (condition-message c) irritants)
                 (format "~a~{ ~s~}" (condition-message c) irritants))))]
        [else (with-output-to-string (lambda () (display-condition c)))])))

  ;; A task that raises is reported as a fault, which a failure that another task is waiting to be told is not.
  (define (hold-raise thunk)
    "Calls THUNK and gives what became of it, for held-value."
    (guard (c [(not (cancelled? c)) (cons #f c)])
      (cons #t (thunk))))

  (define (held-value held)
    "What the thunk of hold-raise returned, or a raise of what it raised."
    (if (car held) (cdr held) (raise (cdr held)))))
