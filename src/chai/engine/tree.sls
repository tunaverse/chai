(library (chai engine tree)
  (export place-of place-id place-branch place-messages told-at left-since works-elsewhere history tree-nodes
    record->json record-body)
  (import (chezscheme) (json) (chai engine json) (chai engine errors) (chai engine state)
    (chai engine storage) (chai engine store))

  ;; id: of the record to go on from. branch: what branch-at gives there.
  ;; messages: when something the user said was chosen, all that the same
  ;; request took, each (ID . BODY), to be edited.
  (define-record-type place (nongenerative) (sealed #t) (fields id branch messages))

  (define (body-of row) (string->json (stored-body row)))
  (define (record-body store session id) (body-of (stored-record (storage store) session id)))

  (define (record->json row)
    (object (field "n" (stored-n row)) (field "id" (stored-id row))
      (optional "parent" (stored-parent row)) (field "type" (stored-type row))
      (field "version" (stored-version row)) (field "unknown" (stored-mark row))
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
          (map (lambda (id) (cons id (record-body store session id)))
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
      ;; Not by its type, which can be one that only a later program knows.
      [(not (or (stored-parent row) (= n 1)))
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

  ;; What a fork is told of the work whose start its BRANCH shows, and which
  ;; goes on in the session with the state S; or #f.
  (define (works-elsewhere branch s)
    (let ([works (filter (lambda (w) (member (work-name w) (state-shown branch))) (state-works s))])
      (and (pair? works)
           (apply string-append
             "This conversation is a copy. Work that was started in the original goes on there, and you will not be told of its end:"
             (map (lambda (w) (format "\n~a (~a)" (work-name w) (work-tool w))) works)))))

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
  ;; what the user said, replies, results, news of
  ;; work, compactions, moves with a summary, and whatever has a label. With
  ;; ALL? also the rest of the tree, and the settings where they were chosen.
  ;; The second value is the one the conversation stands at, or #f.
  (define (tree-nodes store session state all?)
    (define rows (map vector->list (tree-rows (storage store) session (state-n state))))
    (define messages (make-hashtable string-hash string=?))
    (define labels (make-hashtable string-hash string=?))
    ;; A record's id -> that of its own node, or of the nearest above it.
    (define nearest (make-hashtable string-hash string=?))
    (define (above id) (and id (hashtable-ref nearest id #f)))
    (define (node id parent type time . more)
      (define label (hashtable-ref labels id #f))
      (apply object (field "id" id) (optional "parent" parent) (field "type" type) (field "time" time)
        (if label (object (field "label" (car label)) (field "label-time" (cdr label))) '()) more))
    (define (label! id type time on text)
      (when (string=? type "label")
        (if text (hashtable-set! labels on (cons text time)) (hashtable-delete! labels on))))
    (for-each
      (lambda (row) (let-values ([(id parent type time text more) (apply values row)]) (label! id type time text more)))
      rows)
    (let loop ([rest rows] [end #f] [nodes '()])
      (if (null? rest)
          (values (reverse nodes) (above (state-end state)))
          (let-values ([(id parent type time text more) (apply values (car rest))])
            (define up (above parent))
            (define labelled? (hashtable-contains? labels id))
            (define (next nodes) (loop (cdr rest) (if parent id end) nodes))
            (define (show! . fields)
              (hashtable-set! nearest id id)
              (next (cons (apply node id up type time fields) nodes)))
            (define (pass! up nodes)
              (when up (hashtable-set! nearest id up))
              (next nodes))
            (define (show-if! shown? . fields)
              (if (or shown? labelled? all?) (apply show! fields) (pass! up nodes)))
            (case type
              [("user-message")
               (hashtable-set! messages id (cons (or text "") time))
               (next nodes)]
              [("label") (next nodes)]
              [("settings")
               (next (if all? (cons (node id (above end) type time (field "text" text)) nodes) nodes))]
              [("model-started")
               (let place ([taken (items (string->json text))] [up up] [nodes nodes])
                 (cond
                   [(pair? taken)
                    (let ([said (hashtable-ref messages (car taken) '("" . #f))])
                      (place (cdr taken) (car taken)
                        (cons (node (car taken) up "user-message" (cdr said) (field "text" (car said))) nodes)))]
                   [labelled?
                    (hashtable-set! nearest id id)
                    (next (cons (node id up type time) nodes))]
                   [else (pass! up nodes)]))]
              [("message") (show! (field "text" (or text "")) (field "calls" (string->json more)))]
              [("tool-result") (show! (field "name" text) (field "outcome" more))]
              [("work-told") (show! (field "text" text))]
              [("message-abandoned") (show-if! text (optional "text" text) (optional "purpose" more))]
              [("context-opened") (show-if! (equal? text "compaction") (field "text" text))]
              [("moved") (show-if! text (optional "text" text))]
              [else (show-if! #f (optional "text" text) (optional "purpose" more))]))))))
