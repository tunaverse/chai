(library (agent settings)
  (export settings->json settings-problem)
  (import (chezscheme) (agent json))

  ;; A value of #f takes a setting away.
  (define (or-none valid?) (lambda (value) (or (not value) (valid? value))))
  (define (word? x) (and (string? x) (not (string=? x ""))))
  (define (above-zero? x) (and (fixnum? x) (fx> x 0)))
  (define (variables? x)
    (or (null? x) (and (pair? x) (for-all (lambda (v) (and (word? (car v)) (string? (cdr v)))) x))))

  (define known
    (list (cons "provider" word?) (cons "model" word?) (cons "effort" word?)
      (cons "max-output" above-zero?) (cons "step-limit" above-zero?) (cons "name" string?)
      (cons "archived" boolean?) (cons "unattended" boolean?) (cons "environment" variables?)))

  (define (settings->json settings)
    (define (text x) (if (symbol? x) (symbol->string x) x))
    (and (list? settings)
         (for-all (lambda (s) (and (pair? s) (or (symbol? (car s)) (string? (car s))))) settings)
         (map (lambda (s) (cons (text (car s)) (text (cdr s)))) settings)))

  ;; What is wrong with SETTINGS, in words, or #f. FIND-PROVIDER gives #f for
  ;; a name that is not registered.
  (define (settings-problem settings find-provider)
    (exists
      (lambda (s)
        (let ([valid? (assoc (car s) known)])
          (cond
            [(not valid?) (format "there is no setting named ~s" (car s))]
            [(not ((or-none (cdr valid?)) (cdr s))) (format "~s is not a value for ~a" (cdr s) (car s))]
            [(and (string=? (car s) "provider") (cdr s) (not (find-provider (cdr s))))
             (format "there is no provider named ~s" (cdr s))]
            [else #f])))
      settings)))
