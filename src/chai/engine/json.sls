(library (chai engine json)
  (export json-ref object field optional replace-fields without-fields items)
  (import (chezscheme))

  ;; null reads as absent, as the two mean the same in every record.
  (define (json-ref value . path)
    (cond
      [(null? path) (if (eq? value 'null) #f value)]
      [(and (pair? value) (assoc (car path) value))
       => (lambda (entry) (apply json-ref (cdr entry) (cdr path)))]
      [else #f]))

  (define (object . fields) (apply append fields))
  (define (field name value) (list (cons name value)))
  (define (optional name value) (if value (field name value) '()))

  (define (replace-fields under over)
    (append (remp (lambda (entry) (assoc (car entry) over)) under) over))

  (define (without-fields value names)
    (remp (lambda (entry) (member (car entry) names)) value))

  (define (items value) (if (vector? value) (vector->list value) '())))
