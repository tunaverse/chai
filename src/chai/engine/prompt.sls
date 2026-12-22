;;; What a context tells the model before the conversation, and what of it has
;;; to be told anew when the session's agent changes.
(library (chai engine prompt)
  (export prompt-sections section-changes works-text)
  (import (chezscheme) (chai engine json) (chai engine state) (chai engine registry)
    (chai engine core))

  ;; Two values: (NAME . TEXT) ..., and what went wrong with those that are
  ;; left out.
  (define (prompt-sections engine session state)
    (define registry (registry-of engine state))
    (define view (view-of engine session state))
    (define problems '())
    (define (gives hook valid? . arguments)
      (let* ([result (apply run-hook engine hook (lambda () #f) arguments)]
             [value (and (eq? (car result) 'returned) (cadr result))])
        (cond
          [(and value (valid? value)) value]
          [(and (not value) (eq? (car result) 'returned)) #f]
          [else (set! problems (cons (hook-trouble hook result) problems)) #f])))
    (define (section entry)
      (let ([text (gives (cdr entry) string? view)]) (if text (list (cons (car entry) text)) '())))
    (define (given name text) (if text (list (cons name text)) '()))
    (define (sections? value)
      (and (list? value)
           (for-all (lambda (s) (and (pair? s) (string? (car s)) (string? (cdr s)))) value)))
    (let* ([all
            (append (apply append (map section (registered registry 'section)))
              (given "agent" (json-ref (or (state-agent state) '()) "text"))
              (given "added" (state-setting state "prompt")))]
           [all
            (fold-left (lambda (all hook) (or (gives hook sections? view all) all)) all
              (registered-hooks registry 'context))])
      (values all (reverse problems))))

  ;; The instructions that make what the model was told into WANTED.
  (define (section-changes told wanted)
    (define (instruction name text reads)
      (object (field "text" text) (field "section" name) (optional "reads" reads)))
    (append
      (map (lambda (s)
             (instruction (car s)
               (format "This part of your instructions, ~a, no longer holds." (car s)) #f))
           (remp (lambda (s) (assoc (car s) wanted)) told))
      (map (lambda (s)
             (instruction (car s)
               (if (assoc (car s) told)
                   (format "This part of your instructions, ~a, now reads:\n\n~a" (car s) (cdr s))
                   (cdr s))
               (cdr s)))
           (remp (lambda (s) (equal? s (assoc (car s) told))) wanted))))

  ;; #f when nothing goes on that this branch will be told the end of.
  (define (works-text state)
    (define works (filter (lambda (w) (member (work-name w) (state-shown state))) (state-works state)))
    (and (pair? works)
         (apply string-append "This work goes on, and you will be told when it ends:"
           (map (lambda (w) (format "\n~a (~a)" (work-name w) (work-tool w))) works)))))
