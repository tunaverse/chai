(library (web kept)
  (export make-kept kept-ref kept-set!)
  (import (chezscheme))

  ;; The calls of one reply run on threads of their own, and a table that two of them put into at once loses entries or
  ;; breaks.
  (define-record-type (kept %make-kept kept?) (nongenerative) (sealed #t) (fields table mutex))

  (define (make-kept mutex)
    "A table from keys, compared by equal?, to values, that threads share by holding MUTEX."
    (%make-kept (make-hashtable equal-hash equal?) mutex))

  (define (kept-ref kept key)
    "The value of KEY, or #f."
    (with-mutex (kept-mutex kept) (hashtable-ref (kept-table kept) key #f)))

  (define (kept-set! kept key value)
    (with-mutex (kept-mutex kept) (hashtable-set! (kept-table kept) key value))))
