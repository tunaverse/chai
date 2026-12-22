;;; Every session's state, and the one thread that saves. It works out a
;;; session's next state before it saves a record, so that a record that
;;; cannot follow the others is never saved, and makes the state known only
;;; once the record is on the disk.
(library (agent store)
  (export
    open-store close-store! store? store-folder store-trouble storage
    draft save! save-when! copy-session! delete-session! set-meta!
    session-state branch-at forget-states!
    session-version touch! wait-store! with-store)
  (import (chezscheme) (json) (agent json) (agent errors) (agent system) (agent files) (agent state)
    (rename (agent storage) (open-storage open-database)))

  (define-record-type store (nongenerative) (sealed #t)
    (fields folder
            storage          ; to read from
            lock             ; held as long as the port is open
            mutex work changed
            (mutable orders) ; latest first
            states           ; session -> state, for those in use
            written          ; session -> the last number this process saved
            versions         ; session -> a count of changes, saved or not
            (mutable trouble)   ; #f, or why nothing can be saved now
            (mutable stage)))   ; open, closing or closed

  (define storage store-storage)

  ;; patient?: to be kept until the disk takes it.
  (define-record-type order (nongenerative) (sealed #t) (fields action patient? (mutable outcome)))

  (define (string-table) (make-hashtable string-hash string=?))

  ;; #f when another has the folder open.
  (define (open-store folder)
    (ensure-folder! folder)
    (chmod folder #o700)
    (let ([lock (lock-file! (path-join folder "lock"))])
      (and lock
           (let* ([storage
                   (guard (c [#t (close-port lock) (raise c)])
                     (open-database (path-join folder "sessions.db")))]
                  [store
                   (make-store folder storage lock (make-mutex) (make-condition) (make-condition) '()
                     (string-table) (string-table) (string-table) #f 'open)])
             (make-files-folder! folder)
             ;; What was written for a record that was then not saved.
             (delete-files! folder
               (remp (lambda (name) (file-used? storage name)) (kept-files folder)))
             (fork-thread (lambda () (write-loop store)))
             store))))

  ;; What was ordered before is saved, unless the disk takes nothing.
  (define (close-store! store)
    (with-mutex (store-mutex store)
      (when (eq? (store-stage store) 'open) (store-stage-set! store 'closing))
      (condition-broadcast (store-work store))
      (let loop ()
        (unless (eq? (store-stage store) 'closed)
          (condition-wait (store-changed store) (store-mutex store))
          (loop)))))

  (define-syntax with-store
    (syntax-rules () [(_ store body ...) (with-mutex (store-mutex store) body ...)]))

  ;; READY? is called with the store's mutex held. #f when the time ran out.
  (define wait-store!
    (case-lambda
      [(store ready?) (wait-store! store ready? #f)]
      [(store ready? ms)
       (let ([deadline (and ms (deadline-after ms))])
         (with-store store
           (let loop ()
             (cond
               [(ready?) #t]
               [(eq? (store-stage store) 'closed) (refuse 'closed "the agent is closed")]
               [(if deadline
                    (condition-wait (store-changed store) (store-mutex store) deadline)
                    (condition-wait (store-changed store) (store-mutex store)))
                (loop)]
               [else (and (ready?) #t)]))))]))

  ;; The store's mutex is held.
  (define (bump! store session)
    (hashtable-update! (store-versions store) session add1 0)
    ;; A session shows what those of its subagents wait for.
    (let ([state (hashtable-ref (store-states store) session #f)])
      (when (and state (state-parent state)) (bump! store (car (state-parent state))))))

  (define (session-version store session)
    (hashtable-ref (store-versions store) session 0))

  ;; Something about the session changed that is not a record.
  (define (touch! store session)
    (with-store store (bump! store session) (condition-broadcast (store-changed store))))

  ;; ---------------------------------------------------------------- reading

  (define (entry-of row)
    (reading (stored-n row)
      (lambda ()
        (when (> (stored-version row) known-version) (error #f "it was written by a newer program"))
        (make-entry (stored-n row) (stored-id row) (stored-parent row) (stored-type row)
          (string->json (stored-body row))))))

  (define (reading n read)
    (guard (c [(not (and (session-error? c) (memq (session-error-kind c) '(unreadable closed))))
               (refuse 'unreadable (format "record ~a cannot be read: ~a" n (condition-text c)))])
      (read)))
  (define (reading-entry e read) (reading (entry-n e) read))

  (define no-limit (- (expt 2 62) 1))

  (define (read-branch from session id)
    (branch-state (map entry-of (stored-path from session id -1))
      (lambda (id) (json-ref (string->json (stored-body (stored-record from session id))) "parts"))))

  ;; The branch that ends at a record, #f standing for before the first.
  (define (branch-at store session id)
    (if id (read-branch (store-storage store) session id) empty-state))

  ;; The state after all records there are, given that after some of them.
  (define (read-state from session state)
    (define (there id) (if id (read-branch from session id) empty-state))
    (define (after n) (map entry-of (stored-records from session n no-limit)))
    (if (= (state-n state) 0)
        (let ([joint (last-joint-number from session)])
          (state-from-records (map entry-of (stored-session-facts from session joint))
            (after (- joint 1)) there reading-entry))
        (fold-left (lambda (s e) (reading-entry e (lambda () (advance s e there)))) state
          (after (state-n state)))))

  (define (session-state store session)
    (or (with-store store (hashtable-ref (store-states store) session #f))
        (let loop ([state empty-state])
          (let ([state (read-state (store-storage store) session state)])
            (when (= (state-n state) 0) (refuse 'no-session "there is no such session" session))
            (or (with-store store
                  (or (hashtable-ref (store-states store) session #f)
                      ;; What was read can be older than what was saved
                      ;; meanwhile.
                      (and (>= (state-n state) (hashtable-ref (store-written store) session 0))
                           (begin (hashtable-set! (store-states store) session state) state))))
                (loop state))))))

  ;; Of more than COUNT states, those that KEEP? does not name.
  (define (forget-states! store count keep?)
    (with-store store
      (when (> (hashtable-size (store-states store)) count)
        (vector-for-each
          (lambda (session)
            (unless (keep? session) (hashtable-delete! (store-states store) session)))
          (hashtable-keys (store-states store))))))

  ;; ---------------------------------------------------------------- saving

  ;; What is saved together, apart from the database itself.
  (define-record-type batch (nongenerative) (sealed #t)
    (fields changes
            (mutable states)      ; (session . state) ..., #f for a deleted one
            (mutable unused)))    ; the files to delete once this is saved

  (define (batch-state store batch session)
    (cond
      [(assoc session (batch-states batch)) => (lambda (found) (or (cdr found) empty-state))]
      [(with-store store (hashtable-ref (store-states store) session #f))]
      [else (read-state (batch-changes batch) session empty-state)]))
  (define (batch-state-set! batch session state)
    (batch-states-set! batch (cons (cons session state) (batch-states batch))))

  (define (order! store patient? action)
    (let ([order (make-order action patient? #f)])
      (with-store store
        (unless (eq? (store-stage store) 'open) (refuse 'closed "the agent is closed"))
        (store-orders-set! store (cons order (store-orders store)))
        (condition-signal (store-work store))
        (let loop ()
          (unless (or (order-outcome order) (eq? (store-stage store) 'closed))
            (condition-wait (store-changed store) (store-mutex store))
            (loop))))
      (let ([outcome (order-outcome order)])
        (cond
          [(not outcome) (refuse 'closed "the agent is closed")]
          [(eq? (car outcome) 'done) (cdr outcome)]
          [else (raise (cdr outcome))]))))

  (define-record-type (draft-record new-draft draft?) (nongenerative) (sealed #t)
    (fields (immutable type draft-type) (immutable text draft-text) (immutable body draft-body)
            (immutable request draft-request) (immutable files draft-files)))

  ;; A record to save. REQUEST is a client's id for what it asked, or #f, and
  ;; FILES are those that BODY names, as content->parts gives them.
  (define draft
    (case-lambda
      [(type body) (draft type body #f '())]
      [(type body request) (draft type body request '())]
      [(type body request files)
       ;; What is known at once must be what will be read back.
       (let ([text (json->string body)])
         (new-draft type text (string->json text) request files))]))

  (define (about state)
    (json->string
      (object (field "folder" (json-ref (state-created state) "folder"))
        (optional "name" (state-setting state "name"))
        (optional "archived" (state-setting state "archived"))
        (optional "first"
          (let ([text (state-first state)])
            (and text (substring text 0 (min 200 (string-length text)))))))))

  (define (describe! changes session time state)
    (describe-session! changes session time (and (state-parent state) (car (state-parent state)))
      (about state)))

  ;; Saves DRAFTS together and returns their (n . id)s. EXPECTED is the
  ;; number of the last record that the decision to save them rests on, or
  ;; #f: when another has come since, nothing is saved and the result is #f.
  ;; A request saved before is not saved again; the result is then the one it
  ;; has. A record follows the end of the conversation, but for a moved, which
  ;; begins at the end of THERE, a branch worked out before, as the thread
  ;; that saves for everyone should not read a long one.
  (define save!
    (case-lambda
      [(store session expected patient? drafts)
       (save! store session expected patient? drafts #f)]
      [(store session expected patient? drafts there)
       (order! store patient?
         (lambda (batch)
           (define changes (batch-changes batch))
           (define state (batch-state store batch session))
           (define time (seconds-now))
           (define (saved-before d)
             (let ([row (and (draft-request d) (stored-request changes session (draft-request d)))])
               (and row (cons (stored-n row) (stored-id row)))))
           (define (parent-of type state)
             (cond
               [(not (in-tree? type)) #f]
               [(and there (string=? type "moved")) (state-end there)]
               [else (state-end state)]))
           (define (save-each)
             (let loop ([rest drafts] [state state] [saved '()])
               (if (null? rest)
                   (begin
                     (batch-state-set! batch session state)
                     (describe! changes session time state)
                     (reverse saved))
                   (let* ([d (car rest)] [type (draft-type d)] [n (+ (state-n state) 1)]
                          [id (random-id)] [parent (parent-of type state)]
                          [next (advance state (make-entry n id parent type (draft-body d))
                                  (lambda (id) there))])
                     (write-files! (store-folder store) (draft-files d))
                     (insert-record! changes session n id parent type time (draft-request d)
                       (draft-text d) (map car (draft-files d)))
                     (loop (cdr rest) next (cons (cons n id) saved))))))
           (cond
             [(exists saved-before drafts) => list]
             [(and expected (not (= expected (state-n state)))) #f]
             [(> (state-n state) 0) (save-each)]
             [(string=? (draft-type (car drafts)) "created")
              (insert-session! changes session time)
              (save-each)]
             [else (refuse 'no-session "there is no such session" session)])))]))

  ;; Saves what (DECIDE state) returns, asking again whenever a record came
  ;; between. #f from it saves nothing.
  (define save-when!
    (case-lambda
      [(store session patient? decide) (save-when! store session patient? decide #f)]
      [(store session patient? decide there)
       (let loop ()
         (let* ([state (session-state store session)] [drafts (decide state)])
           (and drafts (or (save! store session (state-n state) patient? drafts there) (loop)))))]))

  ;; Nothing when the session TO is there already.
  (define (copy-session! store from at told to)
    (order! store #f
      (lambda (batch)
        (define changes (batch-changes batch))
        (unless (stored-session-exists? changes to)
          (let ([time (seconds-now)])
            (insert-session! changes to time)
            (copy-branch! changes from at to)
            (insert-record! changes to (+ 1 (stored-last-number changes to)) (random-id) at "forked"
              time #f
              (json->string
                (object (field "from" from) (optional "at" at) (optional "told" told)
                  (field "waiting" '#())))
              '())
            (let ([state (read-state changes to empty-state)])
              (batch-state-set! batch to state)
              (describe! changes to time state)))))))

  (define (delete-session! store session)
    (order! store #f
      (lambda (batch)
        (define changes (batch-changes batch))
        (batch-unused-set! batch (append (files-used-only-by changes session) (batch-unused batch)))
        (delete-stored-session! changes session)
        (batch-state-set! batch session #f))))

  (define (set-meta! store key value)
    (order! store #t (lambda (batch) (set-stored-meta! (batch-changes batch) key value))))

  ;; ---------------------------------------------------------------- the thread that saves

  (define probe-interval 300)

  (define (disk-trouble? c) (or (storage-trouble? c) (i/o-error? c)))

  ;; The orders to carry out; () when there is trouble and it is time to see
  ;; whether it has passed, or when space can be given back meanwhile; #f at
  ;; the end.
  (define (take-orders! store space-left?)
    (with-store store
      (let loop ()
        (cond
          [(pair? (store-orders store))
           (let ([orders (reverse (store-orders store))]) (store-orders-set! store '()) orders)]
          [(not (eq? (store-stage store) 'open)) #f]
          [(store-trouble store)
           (if (condition-wait (store-work store) (store-mutex store) (deadline-after probe-interval))
               (loop)
               '())]
          [space-left? '()]
          [else (condition-wait (store-work store) (store-mutex store)) (loop)]))))

  ;; Each order's outcome, or the condition when the disk took nothing.
  (define (carry-out orders store batch-made!)
    (guard (c [(disk-trouble? c) c])
      (call-with-changes (store-storage store)
        (lambda (changes)
          (define batch (make-batch changes '() '()))
          (define (carry-out-one order)
            (let ([states (batch-states batch)] [unused (batch-unused batch)])
              (guard (c [(disk-trouble? c) (raise c)]
                        [#t
                         (batch-states-set! batch states)
                         (batch-unused-set! batch unused)
                         (cons 'failed c)])
                (cons 'done (call-with-one-change changes (lambda () ((order-action order) batch)))))))
          (batch-made! batch)
          (when (null? orders) (set-stored-meta! changes "probe" (random-id)))
          (let loop ([rest orders] [outcomes '()])
            (if (null? rest)
                (reverse outcomes)
                (loop (cdr rest) (cons (carry-out-one (car rest)) outcomes))))))))

  (define (publish! store batch)
    (for-each
      (lambda (change)
        (let ([session (car change)] [state (cdr change)])
          (cond
            [state
             (hashtable-set! (store-states store) session state)
             (hashtable-set! (store-written store) session (state-n state))]
            [else
             (hashtable-delete! (store-states store) session)
             (hashtable-delete! (store-written store) session)])
          (bump! store session)))
      (reverse (batch-states batch))))

  (define (fail-orders! orders c)
    (for-each (lambda (order) (order-outcome-set! order (cons 'failed c))) orders))

  (define (save-orders! store orders)
    (let* ([batch #f] [outcomes (carry-out orders store (lambda (b) (set! batch b)))])
      (cond
        [(list? outcomes)
         ;; Before the next batch, which could save one of these names again.
         (guard (c [(i/o-error? c) (report 'chez-agent c)])
           (delete-files! (store-folder store)
             (remp (lambda (name) (file-used? (store-storage store) name)) (batch-unused batch))))
         (with-store store
           (for-each order-outcome-set! orders outcomes)
           (publish! store batch)
           (store-trouble-set! store #f)
           (condition-broadcast (store-changed store)))]
        [else
         (with-store store
           (unless (store-trouble store) (report 'chez-agent outcomes))
           (store-trouble-set! store (condition-text outcomes))
           (let-values ([(patient others)
                         (if (eq? (store-stage store) 'open)
                             (partition order-patient? orders)
                             (values '() orders))])
             (fail-orders! others outcomes)
             (store-orders-set! store (append (store-orders store) (reverse patient))))
           (condition-broadcast (store-changed store)))
         (pause! probe-interval)])))

  (define (write-loop store)
    (define (finish! c)
      (with-store store
        (store-stage-set! store 'closing)
        (fail-orders! (store-orders store) c)
        (store-orders-set! store '()))
      ;; Whoever waits for the end may open the folder again at once.
      (close-storage! (store-storage store))
      (close-port (store-lock store))
      (with-store store
        (store-stage-set! store 'closed)
        (condition-broadcast (store-changed store))))
    (define closed (guard (c [#t c]) (refuse 'closed "the agent is closed")))
    ;; Whoever waits for this thread would wait for ever.
    (guard (c [#t (report 'chez-agent c) (finish! c)])
      (let loop ([space-left? #t])
        (let ([orders (take-orders! store space-left?)])
          (cond
            [(not orders) (finish! closed)]
            [(or (pair? orders) (store-trouble store)) (save-orders! store orders) (loop #t)]
            [else
             (loop
               (guard (c [(disk-trouble? c) #f]) (give-back-pages! (store-storage store))))]))))))
