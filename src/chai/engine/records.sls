;;; The types of record this program knows. Each record is saved with a mark
;;; for the programs that do not know its type or its version: ignore, when a
;;; session can be read without it, and stop.
(library (chai engine records)
  (export in-tree? type-version record-mark known?)
  (import (chezscheme) (chai engine json))

  (define-record-type kind (nongenerative) (sealed #t) (fields place version mark))

  (define-syntax define-kinds
    (syntax-rules ()
      [(_ table [place mark type ...] ...)
       (define table
         (let ([kinds (make-hashtable string-hash string=?)])
           (for-each (lambda (t) (hashtable-set! kinds t (make-kind 'place 1 (symbol->string 'mark))))
             '(type ...))
           ...
           kinds))]))

  ;; What is in the tree hangs from the record before it on its branch, and
  ;; created is the root.
  (define-kinds kinds
    [tree stop
     "created" "context-opened" "instruction" "tools-changed" "effort-changed" "model-started"
     "message" "message-abandoned" "vendor-data-cut" "tool-started" "tool-result" "request" "answer"
     "work-told" "user-command" "hidden" "turn-ended" "moved" "forked"]
    [tree ignore "plugin-data"]
    [session stop
     "settings" "user-message" "taken-back" "tools-offered" "cancel" "continue" "resumed"
     "context-asked" "summary-asked" "work-ended" "work-asked"]
    [session ignore "label" "notice" "usage"])

  (define (kind-of type) (hashtable-ref kinds type #f))
  (define (in-tree? type)
    (let ([kind (kind-of type)]) (and kind (eq? (kind-place kind) 'tree))))
  (define (type-version type) (kind-version (kind-of type)))
  (define (known? type version)
    (let ([kind (kind-of type)]) (and kind (<= version (kind-version kind)))))

  ;; A command that the model is not shown changes nothing for whoever cannot
  ;; read it.
  (define (record-mark type body)
    (if (and (string=? type "user-command") (not (json-ref body "shown")))
        "ignore"
        (kind-mark (kind-of type)))))
