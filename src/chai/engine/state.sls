;;; The state is a value, and a record gives the next one, so that a running
;;; session, a restart and a client's question all use the same procedure.
;;;
;;; The records are read twice. What belongs to the session, such as its
;;; settings and its queue, comes from every record. The conversation, and the
;;; turn that goes on in it, come from one branch.
(library (chai engine state)
  (export
    make-entry entry-n
    empty-state advance state-from-records branch-state in-tree?

    state-n state-end state-created state-settings state-setting state-parent state-offered
    state-labels state-spent state-first state-pending state-turn state-ended
    state-context state-tools state-effort state-changes state-items state-cut state-usage state-data
    state-open? state-cancelled? state-calls state-asking state-asked state-asked-at state-tries
    state-failure state-retry-at state-requests state-held state-halted state-stopped? state-moving state-owed-here?
    state-unknown? current-tools find-call same-conversation?

    item-kind item-n item-id item-value
    context-n context-id context-system context-tools context-effort context-summary
    pending-id pending-parts pending-mode pending-author
    call-state-id call-state-name call-state-part call-state-status call-state-done?
    call-state-data call-state-locks call-state-answers
    asked-id asked-call asked-kind asked-question
    tool-named

    next-step idle? work-left? open-calls compaction-point)
  (import (chezscheme) (ai) (chai engine json) (chai engine errors))

  ;; A record type whose instances are changed by copying them:
  ;; (NAME-with object [field value] ...). The fields of blank-NAME are #f.
  (define-syntax define-value-type
    (lambda (x)
      (define (name k . parts)
        (datum->syntax k
          (string->symbol
            (apply string-append
              (map (lambda (p) (if (string? p) p (symbol->string (syntax->datum p)))) parts)))))
      (syntax-case x ()
        [(k type field ...)
         (with-syntax ([make (name #'k "make-" #'type)]
                       [blank (name #'k "blank-" #'type)]
                       [with (name #'k #'type "-with")]
                       [(get ...) (map (lambda (f) (name #'k #'type "-" f)) #'(field ...))])
           #'(begin
               (define-record-type type (nongenerative) (sealed #t) (fields field ...))
               (define blank (make (begin 'field #f) ...))
               (define-syntax with
                 (lambda (y)
                   (syntax-case y ()
                     [(_ object [changed value] (... ...))
                      (let ([given (map cons (syntax->datum #'(changed (... ...)))
                                     #'(value (... ...)))])
                        (for-each
                          (lambda (g)
                            (unless (memq (car g) '(field ...))
                              (syntax-violation 'with "no such field" y (car g))))
                          given)
                        (with-syntax ([(argument (... ...))
                                       (map (lambda (f accessor)
                                              (cond
                                                [(assq f given) => cdr]
                                                [else #`(#,accessor it)]))
                                            '(field ...) (list #'get ...))])
                          #'(let ([it object]) (make argument (... ...)))))])))))])))

  ;; parent is an id, or #f for a record that is not in the tree, and for the
  ;; first that is.
  (define-record-type entry (nongenerative) (sealed #t) (fields n id parent type body))

  (define tree-types
    '("context-opened" "model-started" "message" "message-abandoned" "tool-started" "tool-result"
      "instruction" "tools-changed" "effort-changed" "request" "answer" "moved" "forked"
      "vendor-data-cut" "turn-ended" "plugin-data"))
  (define (in-tree? type) (and (member type tree-types) #t))

  (define-value-type state
    ;; Of the session, from every record.
    n
    end             ; the id of the conversation's last record, or #f
    created settings
    parent          ; (session . call) for the session of a subagent, or #f
    offered         ; (client . its tools) ...
    labels          ; (id . text) ...
    first           ; the first thing said, or #f
    pending turn
    ended           ; the last turn-ended
    spent           ; ((provider . model) uncached read written output cost) ...
    spender         ; the provider and model asked last
    to-move?        ; whether a summary was asked for that is to end in a move
    held            ; #f, or what the queue was held by until the user says so: a turn that
                    ; failed, or a move that did
    ;; Of the branch.
    context
    tools effort    ; as the model was last told
    changes         ; tools-changed that no request has shown yet, oldest first
    items           ; the conversation, latest first
    cut             ; the vendor's own data before this number is not sent
    usage data
    ;; Of the turn, from the records since the last move.
    open? cancelled? calls
    asking          ; what a request without its outcome is for: "reply", "summary",
                    ; "branch-summary", or #f
    asked asked-at  ; the id and number of the last model-started
    owed?           ; this turn's last question has no whole reply yet
    left?           ; an earlier turn ended with one owed
    stop            ; why this turn's last reply stopped
    steps           ; replies since the user last said to go on
    tries failure retry-at compacted?
    wanted          ; #f, "summary" or "reload"
    moving          ; the summary-asked that a move waits for, or #f
    requests resumes
    halted)         ; #f, or why nothing goes on until the user says so: reboot or crashes

  (define-record-type context (nongenerative) (sealed #t) (fields n id system tools effort summary))
  (define-record-type pending (nongenerative) (sealed #t) (fields id parts mode author))
  (define-record-type asked (nongenerative) (sealed #t) (fields id call kind question))

  ;; A piece of the conversation. n and id are those of the record that gave
  ;; it its place, which for a user's message is the model-started that took
  ;; it. Along a branch n only grows. value, by kind:
  ;;   user                            the parts
  ;;   instruction, told, left         the text
  ;;   tools                           the tools-changed
  ;;   effort                          the effort
  ;;   reply                           the reply
  ;;   result                          #(TOOL-CALL PARTS ERROR?)
  (define-record-type item (nongenerative) (sealed #t) (fields kind n id value))

  (define-value-type call-state
    id
    part            ; the tool-call in the reply
    status          ; new, cut, asked, allowed, denied, started or done
    data locks outcome
    words           ; what the user said with a refusal
    answers)
  (define (call-state-name c) (tool-call-name (call-state-part c)))
  (define (call-state-done? c) (eq? (call-state-status c) 'done))

  (define empty-state
    (state-with blank-state [n 0] [settings '()] [offered '()] [labels '()] [pending '()] [turn 1]
      [spent '()] [tools '()] [changes '()] [items '()] [cut 0] [data '()] [calls '()] [steps 0]
      [tries 0] [requests '()] [resumes 0]))

  (define (state-setting s name) (json-ref (state-settings s) name))

  (define (misfit what . irritants) (apply refuse 'out-of-date what irritants))

  (define (find-call s id) (find (lambda (c) (string=? (call-state-id c) id)) (state-calls s)))

  (define (change-call s id f)
    (state-with s
      [calls (map (lambda (c) (if (string=? (call-state-id c) id) (f c) c)) (state-calls s))]))

  (define (open-calls s) (remp call-state-done? (state-calls s)))
  (define (settled? s) (for-all call-state-done? (state-calls s)))
  (define (state-unknown? s)
    (and (state-open? s) (settled? s)
         (exists (lambda (c) (equal? (call-state-outcome c) "unknown")) (state-calls s))))

  (define (tool-named name tools)
    (find (lambda (t) (equal? (json-ref t "name") name)) tools))

  (define (changed-tools tools changes)
    (fold-left
      (lambda (tools change)
        (let ([added (items (json-ref change "added"))] [removed (items (json-ref change "removed"))])
          (append
            (remp
              (lambda (t)
                (let ([name (json-ref t "name")]) (or (member name removed) (tool-named name added))))
              tools)
            added)))
      tools changes))

  ;; What the model will have been told once the changes that wait are sent.
  (define (current-tools s) (changed-tools (state-tools s) (state-changes s)))

  (define (split-pending s ids what)
    (for-each
      (lambda (id)
        (unless (exists (lambda (p) (equal? (pending-id p) id)) (state-pending s)) (misfit what id)))
      ids)
    (remp (lambda (p) (member (pending-id p) ids)) (state-pending s)))

  (define (add-spent-entry spent entry)
    (define (sum a b) (cond [(not a) b] [(not b) a] [else (+ a b)]))
    (let ([old (assoc (car entry) spent)])
      (cons (if old (cons (car old) (map sum (cdr old) (cdr entry))) entry)
        (remp (lambda (e) (equal? (car e) (car entry))) spent))))

  (define (add-spent s usage cost)
    (define (count name) (or (json-ref usage name) 0))
    (if (and usage (state-spender s))
        (state-with s
          [spent
           (add-spent-entry (state-spent s)
             (list (state-spender s) (count "uncached") (count "cache-read") (count "cache-write")
               (count "output") cost))])
        s))

  (define (add-child-spent s entries)
    (state-with s
      [spent
       (fold-left
         (lambda (spent e)
           (define (count name) (or (json-ref e name) 0))
           (add-spent-entry spent
             (list (cons (json-ref e "provider") (json-ref e "model")) (count "uncached")
               (count "cache-read") (count "cache-write") (count "output") (json-ref e "cost"))))
         (state-spent s) entries)]))

  (define (first-text parts) (exists (lambda (part) (json-ref part "text")) (items parts)))

  (define (replace-entry entries key value)
    (append (remp (lambda (e) (equal? (car e) key)) entries) (if value (list (cons key value)) '())))

  (define (advance-session s e)
    (define body (entry-body e))
    (define type (entry-type e))
    (define (get . path) (apply json-ref body path))
    (define (next-turn s) (state-with s [turn (+ (state-turn s) 1)]))
    (unless (= (entry-n e) (+ (state-n s) 1)) (misfit "a record is missing before" (entry-n e)))
    (unless (eq? (= (entry-n e) 1) (string=? type "created"))
      (misfit "a session begins with created, and has no other"))
    (let ([s (state-with s [n (entry-n e)] [end (if (in-tree? type) (entry-id e) (state-end s))])])
      (case type
        [("created")
         (state-with s [created body]
           [parent (and (get "parent") (cons (get "parent" "session") (get "parent" "call")))])]
        [("settings") (state-with s [settings (replace-fields (state-settings s) body)])]
        [("tools-offered")
         (state-with s
           [offered
            (replace-entry (state-offered s) (get "client")
              (let ([tools (items (get "tools"))]) (and (pair? tools) tools)))])]
        [("label") (state-with s [labels (replace-entry (state-labels s) (get "on") (get "text"))])]
        [("user-message")
         (state-with s
           [first (or (state-first s) (first-text (get "parts")))]
           [pending
            (append (state-pending s)
              (list (make-pending (entry-id e) (get "parts") (get "mode") (get "author"))))])]
        [("taken-back")
         (let ([left (split-pending s (items (get "messages")) "is not waiting")])
           (state-with s [pending left] [held (and (pair? left) (state-held s))]))]
        [("cancel")
         (state-with s [pending (split-pending s (items (get "messages")) "is not waiting")])]
        [("continue") (state-with s [held #f])]
        [("summary-asked")
         (state-with s [to-move? #t] [held (and (eq? (state-held s) 'failed) 'failed)])]
        [("model-started")
         (state-with s
           [pending (split-pending s (items (get "takes")) "takes a message that is not waiting")]
           [spender (cons (or (get "provider") "") (or (get "model") ""))])]
        [("message" "message-abandoned") (add-spent s (get "reply" "usage") (get "reply" "cost"))]
        [("context-opened") (add-spent s (get "usage") (get "cost"))]
        [("tool-result") (add-child-spent s (items (get "spent")))]
        ;; The number is new after a move too, or a cancel of the summary's
        ;; turn that came late would stop the next one.
        ;; What a failed turn held was not sent for this place either.
        [("moved")
         (state-with (next-turn (add-spent s (get "usage") (get "cost")))
           [to-move? #f] [held (and (eq? (state-held s) 'failed) (pair? (state-pending s)) 'failed)])]
        ;; What waits was sent in the belief that this turn would end well, or
        ;; that the user would be elsewhere by then.
        [("turn-ended")
         (state-with (next-turn s) [ended body] [to-move? #f]
           [held
            (and (not (member (get "reason") '("done" "cancelled"))) (pair? (state-pending s))
                 (if (and (state-to-move? s) (not (state-held s))) 'move 'failed))])]
        [("forked")
         (state-with (next-turn s)
           [parent #f] [pending '()] [spent '()] [ended #f] [to-move? #f] [held #f])]
        [("resumed" "context-asked" "tool-started" "instruction"
          "tools-changed" "effort-changed" "request" "answer" "vendor-data-cut" "plugin-data")
         s]
        [else (misfit "a record of an unknown type" type)])))

  (define (item-of kind e value) (make-item kind (entry-n e) (entry-id e) value))
  (define (add-items s . new) (state-with s [items (append (reverse new) (state-items s))]))

  ;; Whether the model can be asked to go on from here although nobody says
  ;; anything.
  (define (state-owed-here? s) (or (state-left? s) (state-owed? s) (pair? (state-calls s))))

  ;; Whether nothing goes on until the user says so. A summary that he asked
  ;; for does, while the queue is held.
  (define (state-stopped? s)
    (and (or (state-halted s) (and (state-held s) (not (state-moving s)))) #t))

  (define (close-turn s)
    (state-with s
      [left? (state-owed-here? s)] [open? #f] [owed? #f] [cancelled? #f] [calls '()] [asking #f]
      [stop #f] [steps 0] [tries 0] [failure #f] [retry-at #f] [wanted #f] [moving #f] [compacted? #f]
      [requests '()] [resumes 0] [halted #f]))

  (define (reply-calls e reply)
    (define status
      (case (reply-stop reply) [(tool-calls) 'new] [(length) 'cut] [else #f]))
    (define parts (if status (filter tool-call? (reply-parts reply)) '()))
    ;; Our own ids, since vendors repeat theirs.
    (map (lambda (part place)
           (make-call-state (format "c~a_~a" (json-ref (entry-body e) "asked") place) part status
             #f '() #f #f '()))
         parts (map add1 (iota (length parts)))))

  (define (shown-text? reply)
    (exists (lambda (p) (and (text? p) (not (string=? (text-content p) "")))) (reply-parts reply)))

  ;; S is what advance-session gave for WAS, and TAKEN gives the parts of each
  ;; of the messages with these ids.
  (define (advance-branch was s e taken)
    (define n (entry-n e))
    (define body (entry-body e))
    (define (get . path) (apply json-ref body path))
    (define (unfinished-call)
      (let ([c (or (find-call s (get "call")) (misfit "no such call" (get "call")))])
        (when (call-state-done? c) (misfit "the call has its result" (get "call")))
        c))
    (define (check-settled) (unless (settled? s) (misfit "a call has no result")))
    (define (check-asked)
      (unless (and (state-asking s) (equal? (get "asked") (state-asked s)))
        (misfit "answers no request that is open" (get "asked"))))
    (case (entry-type e)
      [("context-opened")
       (check-settled)
       (let* ([kept (get "kept")]
              [from (and kept
                         (or (find (lambda (i)
                                     (and (equal? (item-id i) kept) (memq (item-kind i) '(user reply))))
                               (state-items s))
                             (misfit "keeps what the context before does not show" kept)))]
              [tools (items (get "tools"))])
         (state-with s
           [context
            (make-context n (entry-id e) (get "system") tools (get "effort") (get "summary"))]
           [tools tools] [effort (get "effort")] [changes '()] [cut n] [wanted #f] [asking #f]
           [tries 0] [failure #f] [retry-at #f]
           [compacted? (or (state-compacted? s) (equal? (get "why") "compaction"))]
           ;; Changes were told against the context before.
           [items
            (filter
              (lambda (i)
                (and (or (not from) (>= (item-n i) (item-n from)))
                     (not (memq (item-kind i) '(tools effort)))))
              (state-items s))]))]
      [("instruction") (add-items s (item-of 'instruction e (get "text")))]
      [("tools-changed") (state-with s [changes (append (state-changes s) (list body))])]
      [("effort-changed")
       (add-items (state-with s [effort (get "effort")]) (item-of 'effort e (get "effort")))]
      [("model-started")
       (check-settled)
       (unless (state-context s) (misfit "no context is open"))
       (when (state-stopped? s) (misfit "the session is held"))
       (let* ([users (map (lambda (parts) (item-of 'user e parts)) (taken (items (get "takes"))))]
              [reply? (equal? (get "purpose") "reply")]
              [s (state-with s
                   [asking (get "purpose")] [asked (entry-id e)] [asked-at n] [open? #t]
                   [retry-at #f] [owed? (or (state-owed? s) reply?)]
                   [left? (and (state-left? s) (not reply?))])])
         (if reply?
             (apply add-items
               (state-with s [calls '()] [tools (current-tools s)] [changes '()])
               (append (map (lambda (change) (item-of 'tools e change)) (state-changes s)) users))
             (apply add-items s users)))]
      [("message")
       (check-asked)
       (unless (equal? (state-asking s) "reply") (misfit "no reply was asked for"))
       (let ([reply (json->message (get "reply"))])
         (add-items
           (state-with s
             [asking #f] [owed? #f] [tries 0] [failure #f] [resumes 0] [compacted? #f]
             [steps (+ (state-steps s) 1)] [stop (reply-stop reply)]
             [usage (get "reply" "usage")] [calls (reply-calls e reply)])
           (item-of 'reply e reply)))]
      [("message-abandoned")
       (check-asked)
       (let* ([failure (get "failure")] [kind (json-ref failure "kind")]
              [reply? (equal? (state-asking s) "reply")]
              [reply (and reply? (equal? kind "cancelled") (get "reply")
                          (json->message (get "reply")))]
              [compact? (and reply? (equal? kind "too-long") (not (state-compacted? s)))]
              [s (state-with s
                   [asking #f] [tries (+ (state-tries s) 1)] [retry-at (get "retry-at")]
                   [wanted (if compact? "summary" (state-wanted s))]
                   [failure (and (not compact?) failure)])])
         ;; What the user saw before he stopped it, the model must know it
         ;; said. It cannot be asked to go on from its own words.
         (if (and reply (shown-text? reply))
             (add-items (state-with s [owed? #f]) (item-of 'reply e reply))
             s))]
      [("vendor-data-cut") (state-with s [cut n] [failure #f] [tries 0])]
      ;; A second one means that the first came to nothing.
      [("tool-started")
       (unfinished-call)
       (when (state-cancelled? s) (misfit "the turn was cancelled"))
       (change-call s (get "call")
         (lambda (c)
           (call-state-with c [status 'started] [data (get "data")] [locks (items (get "locks"))])))]
      [("tool-result")
       (let ([c (unfinished-call)])
         (add-items
           (state-with
             (change-call s (get "call")
               (lambda (c) (call-state-with c [status 'done] [outcome (get "outcome")])))
             [resumes 0]
             [requests (remp (lambda (r) (equal? (asked-call r) (get "call"))) (state-requests s))])
           (item-of 'result e
             (vector (call-state-part c) (get "parts") (not (equal? (get "outcome") "done"))))))]
      [("request")
       (let ([c (unfinished-call)] [approval? (equal? (get "kind") "approval")])
         (when (and approval? (not (eq? (call-state-status c) 'new)))
           (misfit "asked already" (get "call")))
         (state-with
           (if approval?
               (change-call s (get "call") (lambda (c) (call-state-with c [status 'asked])))
               s)
           [requests
            (append (state-requests s)
              (list (make-asked (entry-id e) (get "call") (get "kind") (get "question"))))]))]
      [("answer")
       (let ([r (or (find (lambda (r) (equal? (asked-id r) (get "request"))) (state-requests s))
                    (misfit "nothing to answer" (get "request")))])
         (state-with
           (change-call s (asked-call r)
             (lambda (c)
               (cond
                 [(not (equal? (asked-kind r) "approval"))
                  (call-state-with c [answers (append (call-state-answers c) (list (get "value")))])]
                 [(equal? (get "value") "allow") (call-state-with c [status 'allowed])]
                 [else (call-state-with c [status 'denied] [words (get "words")])])))
           [requests (remq r (state-requests s))]))]
      [("plugin-data")
       (state-with s
         [data
          (cons (cons (get "name") (get "value"))
            (remp (lambda (d) (equal? (car d) (get "name"))) (state-data s)))])]
      [("cancel") (state-with s [cancelled? #t])]
      [("continue")
       (cond
         [(and (not (state-open? s)) (state-left? s) (not (state-halted s))
               (not (eq? (state-held was) 'move)))
          (state-with s [open? #t] [owed? #t] [left? #f] [failure #f] [tries 0] [steps 0] [resumes 0])]
         [(or (state-halted s) (state-held was)) (state-with s [halted #f] [resumes 0])]
         [(state-unknown? s)
          (state-with s
            [resumes 0]
            [calls
             (map (lambda (c)
                    (if (equal? (call-state-outcome c) "unknown")
                        (call-state-with c [outcome "told"])
                        c))
                  (state-calls s))])]
         [else (misfit "nothing waits to be continued")])]
      [("context-asked") (state-with s [wanted (get "how")])]
      [("summary-asked") (state-with s [moving body] [open? #t])]
      [("resumed")
       (let ([resumes (+ (state-resumes s) (if (equal? (get "after") "crash") 1 0))])
         (state-with s [resumes resumes]
           [halted
            (cond
              [(equal? (get "after") "reboot") 'reboot]
              [(>= resumes 2) 'crashes]
              [else (state-halted s)])]))]
      [("turn-ended")
       (check-settled)
       (close-turn s)]
      [("moved" "forked")
       (let ([s (close-turn s)] [told (get "told")])
         (if told (add-items s (item-of (if (get "summary") 'left 'told) e told)) s))]
      [else s]))

  (define (parts-of pending ids)
    (map (lambda (id) (pending-parts (find (lambda (p) (equal? (pending-id p) id)) pending))) ids))

  ;; The state after E, or a refusal when E cannot follow. BRANCH-AT gives,
  ;; for the id of a record, what branch-state gives for its path; it is asked
  ;; only when E is a moved or a forked.
  (define (advance s e branch-at)
    (define type (entry-type e))
    (define (get name) (json-ref (entry-body e) name))
    (define (check-turn)
      (unless (eqv? (get "turn") (state-turn s)) (misfit "that turn has ended" (get "turn"))))
    (define joint? (member type '("moved" "forked")))
    (cond
      [(not (in-tree? type)) (when (entry-parent e) (misfit "has no place in the tree" type))]
      [(string=? type "moved") (void)]
      [(not (equal? (entry-parent e) (state-end s)))
       (misfit "does not follow the end of the conversation" (entry-parent e))])
    (case type
      [("cancel") (check-turn) (unless (state-open? s) (misfit "no turn is open"))]
      ;; One that comes late must not take up a turn that was cancelled since,
      ;; nor ask the model where the user has moved to.
      [("continue") (check-turn)]
      [("turn-ended") (unless (state-open? s) (misfit "no turn is open"))]
      [("context-asked") (when (state-moving s) (misfit "the session is moving"))]
      [("summary-asked") (when (state-open? s) (misfit "the session is working"))]
      [("moved")
       (unless (entry-parent e) (misfit "a move goes to a record"))
       ;; Once a summary was asked for, only that summary ends the wait.
       (when (if (state-moving s)
                 (or (state-cancelled? s) (not (equal? (state-asking s) "branch-summary"))
                     (not (equal? (get "asked") (state-asked s)))
                     (not (equal? (entry-parent e) (json-ref (state-moving s) "to"))))
                 (state-open? s))
         (misfit "the session is working"))])
    (let ([next (advance-session s e)])
      (advance-branch s
        (if joint?
            (let ([there (branch-at (entry-parent e))])
              (unless (settled? there) (misfit "a call has no result there" (entry-parent e)))
              (with-branch next there))
            next)
        e
        (lambda (ids) (parts-of (state-pending s) ids)))))

  (define (with-branch s there)
    (state-with s
      [context (state-context there)] [tools (state-tools there)] [effort (state-effort there)]
      [changes (state-changes there)] [items (state-items there)] [cut (state-cut there)]
      [usage (state-usage there)] [data (state-data there)]
      [owed? (state-owed? there)] [left? (state-left? there)] [calls (state-calls there)]
      [asked (state-asked there)] [asked-at (state-asked-at there)]))

  ;; What a path alone says, its entries oldest first. MESSAGE-PARTS gives the
  ;; parts of the user's message with an id.
  (define (branch-state path message-parts)
    (fold-left
      (lambda (s e)
        (state-with (advance-branch s s e (lambda (ids) (map message-parts ids)))
          [n (entry-n e)] [end (entry-id e)]))
      empty-state path))

  ;; The state after all of a session's records. BEFORE, those before the last
  ;; moved or forked, are read for the session only, and may lack what
  ;; advance-session does not look at. READING is called with an entry and what
  ;; reads it.
  (define (state-from-records before after branch-at reading)
    (define (reader advance) (lambda (s e) (reading e (lambda () (advance s e)))))
    (fold-left (reader (lambda (s e) (advance s e branch-at)))
      (fold-left (reader advance-session) empty-state before)
      after))

  ;; Whether the model would be sent the same at both, apart from being told
  ;; of a move.
  (define (same-conversation? a b)
    (define (shown s)
      (let loop ([items (state-items s)])
        (if (and (pair? items) (eq? (item-kind (car items)) 'told)) (loop (cdr items)) items)))
    (define (context s) (and (state-context s) (context-id (state-context s))))
    (define (same? a b)
      (cond
        [(or (null? a) (null? b)) (and (null? a) (null? b))]
        [else
         (and (equal? (item-id (car a)) (item-id (car b))) (eq? (item-kind (car a)) (item-kind (car b)))
              (same? (cdr a) (cdr b)))]))
    (and (equal? (context a) (context b)) (= (state-cut a) (state-cut b)) (same? (shown a) (shown b))))

  (define image-size 4000)

  (define (parts-size parts)
    (apply + (map (lambda (part) (text-size (json-ref part "text"))) (items parts))))
  (define (text-size text) (if text (string-length text) image-size))

  (define (item-size i)
    (define value (item-value i))
    (case (item-kind i)
      [(user) (parts-size value)]
      [(result) (parts-size (vector-ref value 1))]
      [(instruction told left) (string-length value)]
      [(reply)
       (apply +
         (map (lambda (part)
                (cond
                  [(text? part) (string-length (text-content part))]
                  [(tool-call? part) (string-length (tool-call-arguments-text part))]
                  [else 0]))
              (reply-parts value)))]
      [else 0]))

  ;; The item from which to keep all as it is: the earliest place that leaves
  ;; at most a third of the text after it, else the latest one. A place is
  ;; before a reply or what the user said, and so never between a call and its
  ;; result. #f when nothing would be left to summarise.
  (define (compaction-point s)
    (define limit (div (apply + (map item-size (state-items s))) 3))
    (define (place? i) (memq (item-kind i) '(user reply)))
    (define (before? point) (lambda (i) (and (place? i) (< (item-n i) (item-n point)))))
    (let loop ([rest (state-items s)] [size 0] [point #f])
      (if (or (null? rest) (and point (> size limit)))
          (and point (exists (before? point) (state-items s)) point)
          (let ([size (+ size (item-size (car rest)))])
            (loop (cdr rest) size
              (if (and (place? (car rest)) (or (not point) (<= size limit)) (pair? (cdr rest)))
                  (car rest)
                  point))))))

  (define refused-text "The user refused to let this run.")
  (define cancelled-text "The user stopped the turn. This did not run.")
  (define cut-text
    "Your reply reached the output limit before it was finished, so this did not run. Make the call again, with less in it.")

  ;; Everything that may happen now, or () when the session waits for the
  ;; user, or for what is already going on. Each is one of:
  ;;   (idle)
  ;;   (open-context WHY)        WHY: start, reload
  ;;   (ask IDS WHEN)            show the model these messages, not before WHEN
  ;;   (summarize WHEN)          make room in the context
  ;;   (summarize-branch WHEN)   what the move that waits leaves behind
  ;;   (cut-vendor-data)
  ;;   (check CALL)              a call nobody has looked at
  ;;   (start CALL)
  ;;   (settle CALL)             started: find out what became of it
  ;;   (cancel CALL)
  ;;   (finish CALL OUTCOME TEXT)
  ;;   (end-turn REASON MESSAGE)
  (define (next-step s)
    (define unfinished (open-calls s))
    (define (steer? p) (string=? (pending-mode p) "steer"))
    (define (ids pending) (map pending-id pending))
    (define steers (filter steer? (state-pending s)))
    (define (fail message) `((end-turn "failed" ,message)))
    (define (call-step c)
      (case (call-state-status c)
        [(new) `((check ,c))]
        [(allowed) `((start ,c))]
        [(cut) `((finish ,c "not-run" ,cut-text))]
        [(denied)
         (let ([words (call-state-words c)])
           `((finish ,c "denied"
               ,(if words (string-append refused-text " They said: " words) refused-text))))]
        [(started) `((settle ,c))]
        [else '()]))
    (define (cancel-step c)
      (if (eq? (call-state-status c) 'started)
          `(cancel ,c)
          `(finish ,c "cancelled" ,cancelled-text)))
    (define (ask takes when)
      (if (state-context s) `((ask ,(ids takes) ,when)) '((open-context "start"))))
    (define (has-vendor-data?)
      (exists (lambda (i) (and (eq? (item-kind i) 'reply) (> (item-n i) (state-cut s))))
        (state-items s)))
    (define limit (state-setting s "step-limit"))
    (define failure (state-failure s))
    (cond
      [(and (state-cancelled? s) (null? unfinished)) '((end-turn "cancelled" #f))]
      [(state-cancelled? s) (map cancel-step unfinished)]
      [(state-stopped? s) '()]
      [(pair? unfinished) (apply append (map call-step unfinished))]
      [(state-unknown? s)
       (if (state-setting s "unattended")
           (fail "it is not known what became of a tool call, and nobody is there to ask")
           '())]
      [(and failure (equal? (json-ref failure "kind") "vendor-data") (has-vendor-data?))
       '((cut-vendor-data))]
      [(and failure (not (state-retry-at s)))
       `((end-turn ,(if (equal? (json-ref failure "kind") "refusal") "refused" "failed")
           ,(json-ref failure "message")))]
      [(state-moving s) `((summarize-branch ,(state-retry-at s)))]
      [(and (equal? (state-wanted s) "summary") (compaction-point s))
       `((summarize ,(state-retry-at s)))]
      [(equal? (state-wanted s) "summary")
       (if (state-owed? s)
           (fail "the conversation is too long, and nothing in it can be summarised")
           '((open-context "reload")))]
      [(state-wanted s) '((open-context "reload"))]
      [(and (not (state-open? s)) (null? (state-pending s))) '((idle))]
      [(not (state-open? s))
       ;; One follow-up a turn: "then do this" must not merge with "then do
       ;; that".
       (ask (cons (car (state-pending s)) (filter steer? (cdr (state-pending s)))) #f)]
      [(or (pair? (state-calls s)) (state-owed? s) (pair? steers))
       (if (and limit (>= (state-steps s) limit))
           `((end-turn "step-limit" ,(format "the turn reached its limit of ~a replies" limit)))
           (ask steers (state-retry-at s)))]
      [(eq? (state-stop s) 'length)
       '((end-turn "cut" "the reply was cut at the output limit"))]
      [else '((end-turn "done" #f))]))

  (define (idle-step? steps) (and (pair? steps) (eq? (caar steps) 'idle)))
  (define (idle? s) (idle-step? (next-step s)))
  (define (work-left? s)
    (let ([steps (next-step s)]) (and (pair? steps) (not (idle-step? steps))))))
