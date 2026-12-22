;;; The session as a tree: where a move may go, what the model is told of it,
;;; and what a client draws.
(library (agent tree)
  (export place-of place-id place-branch place-messages told-at left-since history tree-nodes
    record->json)
  (import (chezscheme) (json) (agent json) (agent errors) (agent state) (agent storage)
    (agent store))

  ;; id: of the record to go on from, or #f for before the first. branch:
  ;; what branch-at gives there. messages: when something the user said was
  ;; chosen, all that the same request took, each (ID . PARTS), to be edited.
  (define-record-type place (nongenerative) (sealed #t) (fields id branch messages))

  (define (body-of row) (string->json (stored-body row)))

  (define (record->json row)
    (object (field "n" (stored-n row)) (field "id" (stored-id row))
      (optional "parent" (stored-parent row)) (field "type" (stored-type row))
      (field "time" (stored-time row)) (field "body" (body-of row))))

  ;; What the user chose is a record that he can see. Where the conversation
  ;; goes on from follows from it: before what he said, after what he did not
  ;; say, and never between a call and its result.
  (define (place-of store session chosen)
    (define from (storage store))
    (define row
      (or (stored-record from session chosen) (refuse 'out-of-date "there is no such record" chosen)))
    (define n (stored-n row))
    (define (place-at id messages) (make-place id (branch-at store session id) messages))
    (define (before-message)
      (let ([request (or (request-that-took from session chosen n)
                         (refuse 'out-of-date "the model was never shown this message" chosen))])
        (place-at (stored-parent request)
          (map (lambda (id) (cons id (json-ref (body-of (stored-record from session id)) "parts")))
               (items (json-ref (body-of request) "takes"))))))
    ;; Nobody can have moved between a call and its last result, so the
    ;; results are the next ones of these calls.
    (define (after-results calls)
      (let ([results (map (lambda (c)
                            (or (result-of-call from session (call-state-id c) n)
                                (refuse 'out-of-date "a call has no result yet" (call-state-id c))))
                          calls)])
        (place-at
          (stored-id
            (fold-left (lambda (last r) (if (> (stored-n r) (stored-n last)) r last)) (car results)
              (cdr results)))
          '())))
    (cond
      [(string=? (stored-type row) "user-message") (before-message)]
      [(not (in-tree? (stored-type row)))
       (refuse 'out-of-date "this is not part of the conversation" (stored-type row))]
      [else
       (let* ([place (place-at chosen '())] [calls (open-calls (place-branch place))])
         (if (null? calls) place (after-results calls)))]))

  (define not-moved-back
    "The user went back to an earlier point of this conversation, and it goes on from here. Files, and whatever else was changed after this point, were not changed back. Read a file again before you rely on what it held.")
  (define only-moved
    "The user went back to an earlier point of this conversation, and it goes on from here.")

  ;; What the model must be told where a branch goes on, or #f. Whatever was
  ;; done on a branch left earlier was told of when that was left, so only
  ;; what came after this place counts.
  (define (told-at store session branch summary)
    (define changed? (changed-after? (storage store) session (state-end branch)))
    (cond
      [summary
       (string-append (if changed? not-moved-back only-moved)
         "\n\nSummary of what was said and done on the branch that was left:\n" summary)]
      [changed? not-moved-back]
      [else #f]))

  ;; The number after which the branch that ends at END is left when the
  ;; conversation goes on from TO.
  (define (left-since store session end to) (shared-number (storage store) session end to))

  ;; LIMIT records of the branch that ends at END, oldest first, each message
  ;; before the request that took it; and the id to ask for what comes before
  ;; them, or #f.
  (define (history store session end limit)
    (define from (storage store))
    (define path (if end (stored-path from session end limit) '()))
    (define (with-messages row)
      (let ([record (record->json row)])
        (if (string=? (stored-type row) "model-started")
            (append
              (map (lambda (id) (record->json (stored-record from session id)))
                   (items (json-ref record "body" "takes")))
              (list record))
            (list record))))
    (values (apply append (map with-messages path))
      (and (pair? path) (stored-parent (car path)))))

  ;; What a client draws, oldest first, each naming the one it hangs from:
  ;; what the user said, replies, results, compactions, moves with a summary,
  ;; and whatever has a label. The second value is the one the conversation
  ;; stands at, or #f.
  (define (tree-nodes store session state)
    (define texts (make-hashtable string-hash string=?))
    ;; A record's id -> that of its own node, or of the nearest above it.
    (define nearest (make-hashtable string-hash string=?))
    (define (above id) (and id (hashtable-ref nearest id #f)))
    (define (label id) (cond [(assoc id (state-labels state)) => cdr] [else #f]))
    (define (node id parent type . more)
      (apply object (field "id" id) (optional "parent" parent) (field "type" type)
        (optional "label" (label id)) more))
    (let loop ([rest (tree-rows (storage store) session (state-n state))] [nodes '()])
      (if (null? rest)
          (values (reverse nodes) (above (state-end state)))
          (let-values ([(id parent type text more) (vector->values (car rest))])
            (define up (above parent))
            (define (show! . fields)
              (hashtable-set! nearest id id)
              (loop (cdr rest) (cons (apply node id up type fields) nodes)))
            (define (pass! up nodes)
              (when up (hashtable-set! nearest id up))
              (loop (cdr rest) nodes))
            (case type
              [("user-message")
               (hashtable-set! texts id (or text ""))
               (loop (cdr rest) nodes)]
              [("model-started")
               (let place ([taken (items (string->json text))] [up up] [nodes nodes])
                 (cond
                   [(pair? taken)
                    (place (cdr taken) (car taken)
                      (cons
                        (node (car taken) up "user-message"
                          (field "text" (hashtable-ref texts (car taken) "")))
                        nodes))]
                   [(label id)
                    (hashtable-set! nearest id id)
                    (loop (cdr rest) (cons (node id up type) nodes))]
                   [else (pass! up nodes)]))]
              [("message") (show! (field "text" (or text "")) (field "calls" (string->json more)))]
              [("tool-result") (show! (field "name" text) (field "outcome" more))]
              [("context-opened")
               (if (or (equal? text "compaction") (label id)) (show!) (pass! up nodes))]
              [("moved") (if (or text (label id)) (show! (optional "text" text)) (pass! up nodes))]
              [else (if (label id) (show!) (pass! up nodes))])))))

  (define (vector->values v) (apply values (vector->list v))))
