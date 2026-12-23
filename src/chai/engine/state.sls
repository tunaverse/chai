;;; The state is a value, and a record gives the next one, so that a running
;;; session, a restart and a client's question all use the same procedure.
;;;
;;; The records are read twice. What belongs to the session, such as its
;;; settings and its queue, comes from every record. The conversation, and the
;;; turn that goes on in it, come from one branch.
(library (chai engine state)
  (export
    make-entry entry-n
    empty-state advance state-from-records branch-state

    state-n state-end state-created state-configured state-chosen state-folder state-forked-from state-parent state-offered state-labels state-spent
    state-first state-pending state-turn state-ended state-works state-work-number state-questions
    state-answers state-allowed state-holding?

    state-settings state-setting state-chosen-setting state-agent state-agent-mark session-setting merge-settings
    turn-settings own-settings

    state-context state-sections state-agent-told state-tools state-effort state-changes
    state-shown state-items state-cut state-stale state-usage state-window state-data
    state-open? state-cancelled? state-calls state-asking state-asked state-asked-at state-owed?
    state-stop state-steps state-cost state-finished? state-tries state-failure state-retry-at
    state-crowded? state-wanted state-words state-moving state-requests state-held state-halted
    state-stopped? state-owed-here? state-unknown? state-cut-off state-deadline state-borrowed?
    current-tools find-call open-calls call-asked nested-calls new-nested-call find-work work-of-call new-work-name
    same-conversation?

    item-kind item-n item-id item-source item-value
    context-n context-id context-system context-tools context-effort context-summary
    pending-id ids-of pending-body steer? starts?
    call-state-id call-state-name call-state-arguments
    call-state-by call-state-child call-state-child-spent call-state-status call-state-done? call-state-data call-state-locks
    call-state-words call-state-answers
    asked-id asked-call asked-kind asked-body
    work-name work-call work-tool work-child work-begun begun-origin begun-end begun-call new-begun-call begun-call?
    news-work news-about news-begun news-id state-news untold waking-news? work->json
    tool-named)
  (import (chezscheme) (ai) (chai engine json) (chai engine errors) (chai engine records) (only (chai engine system) plain-path))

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

  ;; parent is an id, or #f for a record that is not in the tree, and for its
  ;; root. type is #f for a record of a type that is not known here and that
  ;; may be ignored. time is in seconds.
  (define-record-type entry (nongenerative) (sealed #t) (fields n id parent type body time))

  (define-value-type state
    ;; Of the session, from every record.
    n
    end             ; the id of the conversation's last record
    created
    configured      ; the settings of the configuration when a model was first asked
    chosen          ; those of the session itself
    by-hand         ; the names of those that were chosen since the agent was
    agent-chosen    ; (id of the settings that set it . its definition), or #f
    agent-configured   ; the same, of the configuration
    forked-from     ; the session that this one is a fork of, or #f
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
    works           ; the work that goes on, oldest first
    work-number     ; the highest that a work's name has had
    news            ; what became of work, and what it asked, oldest first
    told-once       ; ids of the news of work that no call began, and that a model was told
    quiet?          ; whether news waits for the user to say something
    questions       ; requests that belong to no call. No model is asked while one holds
    answers         ; (request . answer) ... to those
    allowed         ; what the user allowed for as long as the session lasts
    ;; Of the branch.
    context
    sections        ; (name . text) ... of the prompt, as the model was last told
    agent-told      ; the agent that the model was last told of, as context-opened has it
    tools effort    ; as the model was last told
    changes         ; tools-changed that no request has shown yet, oldest first
    items           ; the conversation, latest first
    cut             ; the vendor's own data before this number is not sent
    stale           ; #f, or why the next request needs a new context
    usage window data
    shown           ; the names of works that the model was told are going on
    told            ; ids of the news that the model was told
    own             ; the settings of the message that began the turn
    borrowed?       ; whether the context is that of the session which this one's was copied
                    ; from for a call, so that it is sent as it was there
    ;; Of the turn, from the records since the last move.
    open? cancelled? calls
    began           ; when it began, later by as long as it waited for its user since
    waiting-since   ; #f, or since when it does
    cut-off         ; #f, or which limit it was cancelled for
    asking          ; what a request without its outcome is for: "reply", "summary",
                    ; "branch-summary", or #f
    asked asked-at  ; the id and number of the last model-started
    owed?           ; this turn's last question has no whole reply yet
    left?           ; an earlier turn ended with one owed
    stop            ; why this turn's last reply stopped
    steps cost      ; replies since the user last said to go on, and what they cost
    finished?       ; a tool said that the turn ends with its result
    tries failure retry-at compacted?
    crowded?        ; making room failed, and is not tried again in this turn
    wanted          ; #f, "summary" or "reload"
    words           ; what the user said of the summary he asked for
    moving          ; the summary-asked that a move waits for, or #f
    requests resumes
    halted)         ; #f, or why nothing goes on until the user says so: reboot, import or crashes

  (define-record-type context (nongenerative) (sealed #t) (fields n id system tools effort summary))
  (define-record-type pending (nongenerative) (sealed #t) (fields id body))
  (define-record-type asked (nongenerative) (sealed #t) (fields id call kind body))
  ;; child: the session that does it, or #f. begun: #f for work of a call's.
  (define-record-type work (nongenerative) (sealed #t) (fields name call tool child begun))
  ;; Work that the user or a plugin began. end: what its end does, starts-turn,
  ;; joins-next or shown. call: stands for the call that there is none of.
  (define-record-type begun (nongenerative) (sealed #t) (fields origin end call))
  ;; about: ended, or the id of what a child asks its parent. wakes?: whether
  ;; it starts a turn. begun: the work, when no call began it, or #f.
  (define-record-type news (nongenerative) (sealed #t) (fields work about wakes? id begun))

  (define (ids-of pending) (list->vector (map pending-id pending)))
  (define (pending-parts p) (json-ref (pending-body p) "parts"))
  (define (pending-mode p) (json-ref (pending-body p) "mode"))
  (define (steer? p) (string=? (pending-mode p) "steer"))
  (define (starts? p) (not (json-ref (pending-body p) "waits")))
  (define (own-settings p) (or (json-ref (pending-body p) "settings") '()))

  ;; A piece of the conversation. n and id are those of the record that gave
  ;; it its place, which for a user's message is the model-started that took
  ;; it. Along a branch n only grows. source is the id of the record that it
  ;; comes from, and asked that of the request that a reply answers, for its
  ;; results too. value, by kind:
  ;;   user, news                  the parts
  ;;   instruction, told, left     the text
  ;;   tools                       the tools-changed
  ;;   effort                      the effort
  ;;   reply                       the reply
  ;;   result                      #(TOOL-CALL PARTS ERROR?)
  (define-record-type item (nongenerative) (sealed #t) (fields kind n id source asked value))

  (define-value-type call-state
    id name
    part            ; the tool-call in the reply, or #f when another call made this one
    by              ; the id of that one, or #f
    changed-arguments
    child           ; the session that does its work, or #f
    child-spent     ; what that had spent before
    status          ; new, cut, asked, allowed, denied, started or done
    data locks outcome
    words           ; what the user said with a refusal
    answers)
  (define (call-state-done? c) (eq? (call-state-status c) 'done))
  ;; #f when the model gave something that is no JSON object.
  (define (call-state-arguments c)
    (or (call-state-changed-arguments c)
        (and (call-state-part c) (tool-call-arguments (call-state-part c)))))

  (define empty-state
    (state-with blank-state [n 0] [configured '()] [chosen '()] [by-hand '()] [offered '()] [labels '()]
      [pending '()] [turn 1] [spent '()] [works '()] [work-number 0] [news '()] [told-once '()] [questions '()]
      [answers '()] [allowed '()] [sections '()] [tools '()] [changes '()] [items '()]
      [cut 0] [data '()] [shown '()] [told '()] [own '()] [calls '()] [steps 0] [cost 0] [tries 0]
      [requests '()] [resumes 0]))

  ;; Each writer has its own names in these, so that one does not undo what
  ;; another chose.
  (define merged-settings '("metadata" "plugins"))

  ;; A value of null takes a setting away.
  (define (merge-settings under over)
    (define (combined entry)
      (let ([before (and (member (car entry) merged-settings) (json-ref under (car entry)))])
        (if (and before (pair? (cdr entry)))
            (cons (car entry) (merge-settings before (cdr entry)))
            entry)))
    (remp (lambda (entry) (memq (cdr entry) '(#f null)))
      (replace-fields under (map combined over))))

  ;; What an agent is, and not how its sessions are set.
  (define of-agents-alone '("name" "description" "text" "prompt" "context" "hidden" "problem" "rules"))
  (define (agent-now s) (or (state-agent-chosen s) (state-agent-configured s)))
  (define (state-agent s) (and (agent-now s) (cdr (agent-now s))))
  (define (state-agent-mark s)
    (let ([agent (agent-now s)])
      (and agent (object (field "name" (json-ref (cdr agent) "name")) (field "set" (car agent))))))

  ;; What the user chose since he chose the agent comes before the agent's.
  (define (state-settings s)
    (define chosen (state-chosen s))
    (define (only names settings) (filter (lambda (e) (member (car e) names)) settings))
    (merge-settings
      (merge-settings (merge-settings (state-configured s) chosen) (without-fields (or (state-agent s) '()) of-agents-alone))
      (only (state-by-hand s) chosen)))
  (define (session-setting s name) (json-ref (state-settings s) name))
  ;; What was chosen for the session itself, whatever its agent has.
  (define (state-chosen-setting s name) (json-ref (state-chosen s) name))

  ;; Those of the message that began this turn, or that begins the next.
  (define (turn-settings s)
    (if (state-open? s)
        (state-own s)
        (let ([first (find starts? (state-pending s))]) (if first (own-settings first) '()))))
  (define (state-setting s name) (or (json-ref (turn-settings s) name) (session-setting s name)))

  ;; Plain, or one that is trusted could be named on the way to another.
  (define (state-folder s) (plain-path (or (session-setting s "folder") (json-ref (state-created s) "folder"))))

  (define (misfit what . irritants) (apply refuse 'out-of-date what irritants))

  (define (find-call s id) (find (lambda (c) (string=? (call-state-id c) id)) (state-calls s)))

  (define (change-call s id f)
    (state-with s
      [calls (map (lambda (c) (if (string=? (call-state-id c) id) (f c) c)) (state-calls s))]))

  (define (open-calls s) (remp call-state-done? (state-calls s)))
  (define (settled? s) (for-all call-state-done? (state-calls s)))
  ;; Those that the call with this id made and that have not ended.
  (define (nested-calls s id) (filter (lambda (c) (equal? (call-state-by c) id)) (open-calls s)))
  ;; One that the call BY makes, as it is before it has a record.
  (define (new-nested-call id by name arguments)
    (call-state-with blank-call-state [id id] [name name] [by by] [changed-arguments arguments] [status 'new]
      [locks '()] [answers '()]))
  ;; That of work which no call began: from the start allowed, and started once
  ;; its tool has said what it is about to do.
  (define (new-begun-call id tool arguments)
    (call-state-with blank-call-state [id id] [name tool] [changed-arguments arguments] [status 'allowed] [locks '()]
      [answers '()]))
  (define (begun-call? c) (not (or (call-state-part c) (call-state-by c))))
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

  (define (work->json w)
    (define begun (work-begun w))
    (object (field "work" (work-name w)) (field "tool" (work-tool w)) (field "call" (work-call w))
      (optional "session" (work-child w))
      (if begun (object (field "origin" (begun-origin begun)) (field "end" (begun-end begun))) '())))
  ;; What new work is called, so that no other work that the model knows of is.
  (define (new-work-name s tool) (format "~a-~a" tool (+ 1 (state-work-number s))))
  (define (number-of name)
    (let loop ([i (string-length name)])
      (if (and (> i 0) (char<=? #\0 (string-ref name (- i 1)) #\9))
          (loop (- i 1))
          (or (string->number (substring name i (string-length name))) 0))))
  (define (find-work s name) (find (lambda (w) (equal? (work-name w) name)) (state-works s)))
  (define (work-of-call s call) (find (lambda (w) (equal? (work-call w) call)) (state-works s)))

  ;; What the model has not been told of the work whose start it was shown. That
  ;; of other work no branch shows, so it is told only once, wherever the
  ;; conversation stands.
  (define (untold s)
    (define (untold? n)
      (if (news-begun n)
          (not (or (equal? (begun-end (work-begun (news-begun n))) "shown") (member (news-id n) (state-told-once s))))
          (and (member (news-work n) (state-shown s)) (not (member (news-id n) (state-told s))))))
    (filter untold? (state-news s)))
  (define (waking-news? s)
    (and (not (state-quiet? s)) (exists news-wakes? (untold s))))

  (define (state-holding? s) (exists (lambda (r) (json-ref (asked-body r) "holds")) (state-questions s)))

  (define (split-pending s ids what)
    (for-each
      (lambda (id)
        (unless (exists (lambda (p) (equal? (pending-id p) id)) (state-pending s)) (misfit what id)))
      ids)
    (remp (lambda (p) (member (pending-id p) ids)) (state-pending s)))
  (define (take-back s messages) (split-pending s (items messages) "is not waiting"))

  (define (sum a b) (cond [(not a) b] [(not b) a] [else (+ a b)]))
  (define (add-spent-entry spent entry)
    (let ([old (assoc (car entry) spent)])
      (cons (if old (cons (car old) (map sum (cdr old) (cdr entry))) entry)
        (remp (lambda (e) (equal? (car e) (car entry))) spent))))

  (define (spent-entry spender usage cost)
    (define (count name) (or (json-ref usage name) 0))
    (list spender (count "uncached") (count "cache-read") (count "cache-write") (count "output") cost))
  (define (spender-of value)
    (cons (or (json-ref value "provider") "") (or (json-ref value "model") "")))

  (define (add-spent s usage cost)
    (if (and usage (state-spender s))
        (state-with s [spent (add-spent-entry (state-spent s) (spent-entry (state-spender s) usage cost))])
        s))
  (define (add-spent-elsewhere s entries)
    (state-with s
      [spent
       (fold-left
         (lambda (spent e) (add-spent-entry spent (spent-entry (spender-of e) e (json-ref e "cost"))))
         (state-spent s) entries)]))

  (define (first-text body)
    (or (json-ref body "typed")
        (exists (lambda (part) (json-ref part "text")) (items (json-ref body "parts")))))

  (define (replace-entry entries key value)
    (append (remp (lambda (e) (equal? (car e) key)) entries) (if value (list (cons key value)) '())))

  (define (choose s id chosen)
    (define agent (assoc "agent" chosen))
    (define others (without-fields chosen '("agent")))
    (define names (map car others))
    (state-with s
      [chosen (merge-settings (state-chosen s) others)]
      [by-hand
       (if agent
           names
           (append (remp (lambda (name) (member name names)) (state-by-hand s)) names))]
      [agent-chosen
       (cond
         [(not agent) (state-agent-chosen s)]
         [(json-ref (cdr agent) "name") (cons id (cdr agent))]
         [else #f])]))

  (define (advance-session before e)
    (define body (entry-body e))
    (define type (entry-type e))
    (define (get . path) (apply json-ref body path))
    (define (next-turn s) (state-with s [turn (+ (state-turn s) 1)]))
    (define (starter-waits? s) (exists starts? (state-pending s)))
    (define (the-work name) (or (find-work before name) (misfit "no such work goes on" name)))
    (define (add-news s about wakes?)
      (state-with s
        [news
         (append (state-news s)
           (list
             (make-news (get "work") about wakes? (entry-id e)
               (let ([w (find-work before (get "work"))]) (and w (work-begun w) w)))))]))
    (unless (= (entry-n e) (+ (state-n before) 1)) (misfit "a record is missing before" (entry-n e)))
    (unless (eq? (= (entry-n e) 1) (equal? type "created"))
      (misfit "a session begins with created, and has no other"))
    (let ([s (state-with before [n (entry-n e)]
               [end (if (or (entry-parent e) (equal? type "created")) (entry-id e) (state-end before))])])
      (case type
        [("created")
         (state-with s [created body]
           [parent (and (get "parent") (cons (get "parent" "session") (get "parent" "call")))])]
        [("settings")
         (if (equal? (get "layer") "configured")
             (state-with s
               [configured (merge-settings (state-configured s) (without-fields (get "settings") '("agent")))]
               [agent-configured
                (let ([agent (get "settings" "agent")])
                  (if (pair? agent) (cons (entry-id e) agent) (state-agent-configured s)))])
             (choose s (entry-id e) (or (get "settings") '())))]
        [("tools-offered")
         (state-with s
           [offered
            (replace-entry (state-offered s) (get "client")
              (let ([tools (items (get "tools"))]) (and (pair? tools) tools)))])]
        [("label") (state-with s [labels (replace-entry (state-labels s) (get "on") (get "text"))])]
        [("user-message")
         (let ([new (make-pending (entry-id e) body)] [old (get "replaces")])
           (when old (split-pending s (list old) "is not waiting"))
           (state-with s
             [first (or (state-first s) (first-text body))]
             [pending
              (if old
                  (map (lambda (p) (if (equal? (pending-id p) old) new p)) (state-pending s))
                  (append (state-pending s) (list new)))]))]
        [("taken-back")
         (let ([left (state-with s [pending (take-back s (get "messages"))])])
           (state-with left [held (and (starter-waits? left) (state-held s))]))]
        [("cancel") (state-with s [pending (take-back s (get "messages"))])]
        [("continue") (state-with s [held #f])]
        [("summary-asked")
         (state-with s [to-move? #t] [held (and (eq? (state-held s) 'failed) 'failed)])]
        [("model-started")
         (state-with s
           [pending (split-pending s (items (get "takes")) "takes a message that is not waiting")]
           [quiet? (and (state-quiet? s) (not (equal? (get "purpose") "reply")))]
           [spender (spender-of body)])]
        [("message" "message-abandoned") (add-spent s (get "reply" "usage") (get "reply" "cost"))]
        [("context-opened") (add-spent s (get "usage") (get "cost"))]
        [("usage") (add-spent-elsewhere s (list (append (or (get "usage") '()) body)))]
        [("tool-result")
         (let ([s (add-spent-elsewhere s (items (get "spent")))])
           (if (equal? (get "outcome") "running")
               (state-with s [work-number (max (state-work-number s) (number-of (get "work")))]
                 [works
                  (append (state-works s)
                    (list (make-work (get "work") (get "call") (get "name") (get "child") #f)))])
               s))]
        [("work-begun")
         (state-with s [work-number (max (state-work-number s) (number-of (get "work")))]
           [works
            (append (state-works s)
              (list
                (make-work (get "work") (get "call") (get "tool") #f
                  (make-begun (get "origin") (get "end") (new-begun-call (get "call") (get "tool") (get "arguments"))))))])]
        ;; A second one means that the first came to nothing.
        [("work-started")
         (let* ([w (the-work (get "work"))] [begun (or (work-begun w) (misfit "a call began this work" (get "work")))])
           (define now
             (make-work (work-name w) (work-call w) (work-tool w) (get "child")
               (make-begun (begun-origin begun) (begun-end begun)
                 (call-state-with (begun-call begun) [status 'started] [data (get "data")] [locks (items (get "locks"))]
                   [child (get "child")] [child-spent (get "child-spent")]))))
           (state-with s [works (map (lambda (x) (if (eq? x w) now x)) (state-works s))]))]
        [("work-told")
         (state-with s [work-number (max (state-work-number s) (number-of (get "work")))]
           [told-once
            (if (exists (lambda (n) (and (news-begun n) (equal? (news-id n) (get "news")))) (state-news s))
                (cons (get "news") (state-told-once s))
                (state-told-once s))])]
        [("work-ended")
         (let ([w (the-work (get "work"))])
           (add-news
             (state-with (add-spent-elsewhere s (items (get "spent")))
               [works (remq w (state-works s))]
               ;; Nobody waits for the answer to what it asked.
               [news (remp (lambda (n) (equal? (news-work n) (get "work"))) (state-news s))])
             'ended
             ;; As after calls like these, the user is to say how it goes on.
             (and (not (member (get "outcome") '("unknown" "cancelled")))
                  (or (not (work-begun w)) (equal? (begun-end (work-begun w)) "starts-turn")))))]
        [("work-asked")
         (the-work (get "work"))
         (add-news s (get "request") #t)]
        [("request")
         (if (get "call")
             s
             (state-with s
               [questions
                (append (state-questions s) (list (make-asked (entry-id e) #f (get "kind") body)))]))]
        [("answer")
         (let ([question (find (lambda (r) (equal? (asked-id r) (get "request"))) (state-questions s))]
               [s (state-with s [pending (take-back s (get "messages"))]
                    [allowed
                     (if (and (equal? (get "value") "allow") (equal? (get "scope") "session"))
                         (cons (get "allowed") (state-allowed s))
                         (state-allowed s))])])
           (if question
               (state-with s [questions (remq question (state-questions s))]
                 [answers (cons (cons (get "request") body) (state-answers s))])
               s))]
        ;; The number is new after a move too, or a cancel of the summary's
        ;; turn that came late would stop the next one.
        ;; What a failed turn held was not sent for this place either. News that
        ;; started a turn here would go on with what the user left.
        [("moved")
         (state-with (next-turn (add-spent s (get "usage") (get "cost")))
           [to-move? #f] [quiet? #t]
           [held (and (eq? (state-held s) 'failed) (starter-waits? s) 'failed)])]
        ;; What waits was sent in the belief that this turn would end well, or
        ;; that the user would be elsewhere by then.
        [("turn-ended")
         (state-with (next-turn s) [ended body] [to-move? #f]
           [quiet? (or (state-quiet? s) (not (equal? (get "reason") "done")))]
           [held
            (and (not (member (get "reason") '("done" "cancelled"))) (starter-waits? s)
                 (if (and (state-to-move? s) (not (state-held s))) 'move 'failed))])]
        ;; What another Chai was told, and who began the session there, is
        ;; nothing to this one.
        [("resumed") (if (equal? (get "after") "import") (state-with s [allowed '()] [questions '()] [parent #f]) s)]
        ;; The work goes on in the session it was started in.
        [("forked")
         (state-with (next-turn s) [forked-from (get "from")]
           [parent (and (get "parent") (cons (get "parent" "session") (get "parent" "call")))]
           [pending '()] [spent '()] [ended #f] [to-move? #f] [held #f] [works '()] [news '()]
           [quiet? #f] [questions '()])]
        [else s])))

  (define (item-at kind e value) (make-item kind (entry-n e) (entry-id e) (entry-id e) #f value))
  (define (add-items s . new) (state-with s [items (append (reverse new) (state-items s))]))

  ;; Whether the model can be asked to go on from here although nobody says
  ;; anything.
  (define (state-owed-here? s) (or (state-left? s) (state-owed? s) (pair? (state-calls s))))

  ;; Whether nothing goes on until the user says so. A summary that he asked
  ;; for does, while the queue is held.
  (define (state-stopped? s)
    (and (or (state-halted s) (and (state-held s) (not (state-moving s)))) #t))

  ;; What the calls spent whose results the turn has.
  (define (add-cost s spent)
    (state-with s [cost (fold-left (lambda (cost e) (sum cost (json-ref e "cost"))) (state-cost s) (items spent))]))

  ;; Without the answers and questions about calls that have not begun, so that
  ;; each is judged again, from what the model asked for.
  (define (with-calls-unjudged s time)
    (state-with (with-requests s (remp (lambda (r) (equal? (asked-kind r) "approval")) (state-requests s)) time)
      [calls
       (map (lambda (c)
              (if (memq (call-state-status c) '(asked allowed))
                  (call-state-with c [status 'new]
                    [changed-arguments (and (call-state-by c) (call-state-changed-arguments c))])
                  c))
            (state-calls s))]))

  ;; Whether the model would be asked something although nobody says anything.
  (define (goes-on? s)
    (or (state-open? s) (exists starts? (state-pending s)) (waking-news? s) (state-wanted s)))

  (define (close-turn s)
    (state-with s
      [left? (state-owed-here? s)] [open? #f] [owed? #f] [cancelled? #f] [calls '()] [asking #f]
      [stop #f] [steps 0] [cost 0] [finished? #f] [tries 0] [failure #f] [retry-at #f] [wanted #f]
      [words #f] [moving #f] [compacted? #f] [crowded? #f] [requests '()] [resumes 0] [halted #f]
      [began #f] [waiting-since #f] [cut-off #f]))

  (define (with-requests s requests time)
    (define since (state-waiting-since s))
    (state-with s [requests requests] [waiting-since (and (pair? requests) (or since time))]
      [began
       (let ([began (state-began s)])
         (if (and began since (null? requests)) (+ began (max 0 (- time since))) began))]))

  ;; When the turn has used up its time, in seconds; #f while it waits for
  ;; its user, or when it has no limit.
  (define (state-deadline s)
    (let ([minutes (state-setting s "minutes")])
      (and minutes (state-open? s) (not (state-cancelled? s)) (state-began s) (not (state-waiting-since s))
           (+ (state-began s) (* 60 minutes)))))

  ;; The id of the request whose reply asked for the call ID, or for the one
  ;; that made it: it stands before the last _.
  (define (call-asked id)
    (let loop ([i (- (string-length id) 1)])
      (cond [(<= i 0) #f] [(char=? (string-ref id i) #\_) (substring id 1 i)] [else (loop (- i 1))])))
  (define (reply-calls e reply)
    (define status
      (case (reply-stop reply) [(tool-calls) 'new] [(length) 'cut] [else #f]))
    (define parts (if status (filter tool-call? (reply-parts reply)) '()))
    ;; Our own ids, since vendors repeat theirs.
    (map (lambda (part place)
           (call-state-with blank-call-state
             [id (format "c~a_~a" (json-ref (entry-body e) "asked") place)] [name (tool-call-name part)]
             [part part] [status status] [locks '()] [answers '()]))
         parts (map add1 (iota (length parts)))))

  (define (shown-text? reply)
    (exists (lambda (p) (and (text? p) (not (string=? (text-content p) "")))) (reply-parts reply)))

  (define removed-parts
    (vector (object (field "type" "text") (field "text" "This was removed by the user."))))

  ;; A reply goes with its results, as a result without its call is refused by
  ;; vendors, and a call without its result is taken for one that was cut.
  (define (without-hidden shown ids)
    (define replies
      (map item-asked (filter (lambda (i) (and (eq? (item-kind i) 'reply) (member (item-source i) ids))) shown)))
    (define (gone? i)
      (or (and (item-asked i) (member (item-asked i) replies))
          (and (member (item-source i) ids) (not (eq? (item-kind i) 'result)))))
    (define (emptied i)
      (if (member (item-source i) ids)
          (make-item 'result (item-n i) (item-id i) (item-source i) (item-asked i)
            (vector (vector-ref (item-value i) 0) removed-parts #f))
          i))
    (map emptied (remp gone? shown)))

  ;; S is what advance-session gave for WAS, and TAKEN gives (id . parts) for
  ;; each of the messages with these ids.
  (define (advance-branch was s e taken)
    (define n (entry-n e))
    (define body (entry-body e))
    (define (get . path) (apply json-ref body path))
    ;; A call that another call makes begins with the first record of it.
    (define (with-call s)
      (define id (get "call"))
      (let ([c (find-call s id)])
        (cond
          [(and c (call-state-done? c)) (misfit "the call has its result" id)]
          [c (state-with s
               [calls
                (map (lambda (x)
                       (if (eq? x c)
                           (call-state-with c
                             [changed-arguments (or (call-state-changed-arguments c) (get "arguments"))])
                           x))
                     (state-calls s))])]
          [(and (get "by") (find-call s (get "by")))
           => (lambda (by)
                (when (call-state-done? by) (misfit "the call that made it has its result" id))
                (state-with s
                  [calls
                   (append (state-calls s) (list (new-nested-call id (get "by") (get "name") (get "arguments"))))]))]
          [else (misfit "no such call" id)])))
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
              [tools (items (get "tools"))]
              [sections
               (map (lambda (section) (cons (json-ref section "name") (json-ref section "text")))
                    (items (get "sections")))]
              [s (state-with s
                   [context
                    (make-context n (entry-id e) (map cdr sections) tools (get "effort") (get "summary"))]
                   [sections sections]
                   [agent-told (get "agent")] [stale #f] [usage #f] [borrowed? #f]
                   [tools tools] [effort (get "effort")] [changes '()] [cut n] [wanted #f]
                   [words #f] [asking #f] [tries 0] [failure #f] [retry-at #f]
                   [compacted? (or (state-compacted? s) (equal? (get "why") "compaction"))]
                   ;; Changes were told against the context before.
                   [items
                    (filter
                      (lambda (i)
                        (and (or (not from) (>= (item-n i) (item-n from)))
                             (not (memq (item-kind i) '(tools effort)))))
                      (state-items s))])])
         (if (get "running") (add-items s (item-at 'told e (get "running"))) s))]
      [("instruction")
       (add-items
         (if (get "section")
             (state-with s [sections (replace-entry (state-sections s) (get "section") (get "reads"))])
             s)
         (item-at 'instruction e (get "text")))]
      [("tools-changed") (state-with s [changes (append (state-changes s) (list body))])]
      [("effort-changed")
       (add-items (state-with s [effort (get "effort")]) (item-at 'effort e (get "effort")))]
      [("work-told")
       (check-settled)
       (add-items (state-with s [told (cons (get "news") (state-told s))]) (item-at 'news e (get "parts")))]
      [("model-started")
       (check-settled)
       (unless (state-context s) (misfit "no context is open"))
       (when (state-stopped? s) (misfit "the session is held"))
       (let* ([users
               (map (lambda (m) (make-item 'user n (entry-id e) (car m) #f (cdr m)))
                    (taken (items (get "takes"))))]
              [reply? (equal? (get "purpose") "reply")]
              [s (state-with s
                   [asking (get "purpose")] [asked (entry-id e)] [asked-at n] [open? #t]
                   [began (or (state-began s) (entry-time e))]
                   [retry-at #f] [owed? (or (state-owed? s) reply?)]
                   [left? (and (state-left? s) (not reply?))])])
         (if reply?
             (apply add-items
               (state-with s [calls '()] [tools (current-tools s)] [changes '()]
                 [finished? #f] [own (or (get "settings") '())] [window (get "window")]
                 [agent-told (get "agent")])
               (append (map (lambda (change) (item-at 'tools e change)) (state-changes s))
                 users))
             (apply add-items s users)))]
      [("message")
       (check-asked)
       (unless (equal? (state-asking s) "reply") (misfit "no reply was asked for"))
       (let ([reply (json->message (get "reply"))])
         (add-items
           (state-with s
             [asking #f] [owed? #f] [tries 0] [failure #f] [resumes 0] [compacted? #f]
             [steps (+ (state-steps s) 1)] [cost (sum (state-cost s) (get "reply" "cost"))]
             [stop (reply-stop reply)] [usage (get "reply" "usage")] [calls (reply-calls e reply)])
           (make-item 'reply n (entry-id e) (entry-id e) (get "asked") reply)))]
      [("message-abandoned")
       (check-asked)
       (let* ([failure (get "failure")] [kind (json-ref failure "kind")] [asking (state-asking s)]
              [reply? (equal? asking "reply")]
              [reply (and reply? (equal? kind "cancelled") (get "reply") (json->message (get "reply")))]
              [compact? (and reply? (equal? kind "too-long") (not (state-compacted? s)))]
              ;; Room that nobody asked for need not be made.
              [passed-over?
               (and (equal? asking "summary") (not (state-wanted s)) (not (get "retry-at"))
                    (not (state-cancelled? s)))]
              [s (state-with s
                   [asking #f] [tries (if passed-over? 0 (+ (state-tries s) 1))] [retry-at (get "retry-at")]
                   [wanted (if compact? "summary" (state-wanted s))]
                   [crowded? (or passed-over? (state-crowded? s))]
                   [own (merge-settings (state-own s) (or (get "settings") '()))]
                   [failure (and (not compact?) (not passed-over?) failure)])])
         ;; What the user saw before he stopped it, the model must know it
         ;; said. It cannot be asked to go on from its own words.
         (if (and reply (shown-text? reply))
             (add-items (state-with s [owed? #f])
               (make-item 'reply n (entry-id e) (entry-id e) (get "asked") reply))
             s))]
      [("vendor-data-cut") (state-with s [cut n] [failure #f] [tries 0])]
      ;; A second one means that the first came to nothing.
      [("tool-started")
       (when (state-cancelled? s) (misfit "the turn was cancelled"))
       (change-call (with-call s) (get "call")
         (lambda (c)
           (call-state-with c [status 'started] [data (get "data")] [locks (items (get "locks"))]
             [child (get "child")] [child-spent (get "child-spent")])))]
      [("tool-result")
       (let* ([s (add-cost (with-call s) (get "spent"))] [id (get "call")] [c (find-call s id)] [running? (equal? (get "outcome") "running")]
              [s (state-with
                   (with-requests
                     (change-call s id (lambda (c) (call-state-with c [status 'done] [outcome (get "outcome")])))
                     (remp (lambda (r) (equal? (asked-call r) id)) (state-requests s)) (entry-time e))
                   [resumes 0] [finished? (or (state-finished? s) (get "ends-turn"))]
                   [shown (if running? (cons (get "work") (state-shown s)) (state-shown s))])])
         (when (pair? (nested-calls s id))
           (misfit "a call that it made has no result" id))
         (if (call-state-by c)
             s
             (add-items s
               (make-item 'result n (entry-id e) (entry-id e) (state-asked s)
                 (vector (call-state-part c) (get "parts") (not (member (get "outcome") '("done" "running"))))))))]
      [("request")
       (if (get "call")
           (let* ([s (with-call s)] [approval? (equal? (get "kind") "approval")])
             ;; A second question takes the first one's place: an import has a
             ;; call asked about again, and the record that says so is not on
             ;; the branch that a path alone is read from.
             (when (and approval? (not (memq (call-state-status (find-call s (get "call"))) '(new asked allowed))))
               (misfit "asked already" (get "call")))
             (with-requests
               (if approval?
                   (change-call s (get "call") (lambda (c) (call-state-with c [status 'asked])))
                   s)
               (append
                 (if approval?
                     (remp (lambda (r) (and (equal? (asked-call r) (get "call")) (equal? (asked-kind r) "approval")))
                       (state-requests s))
                     (state-requests s))
                 (list (make-asked (entry-id e) (get "call") (get "kind") body)))
               (entry-time e)))
           s)]
      [("answer")
       (cond
         [(find (lambda (r) (equal? (asked-id r) (get "request"))) (state-requests s))
          => (lambda (r)
               (state-with
                 (with-requests
                   (change-call s (asked-call r)
                     (lambda (c)
                       (cond
                         [(not (equal? (asked-kind r) "approval"))
                          (call-state-with c [answers (append (call-state-answers c) (list (get "answers")))])]
                         [(equal? (get "value") "allow") (call-state-with c [status 'allowed])]
                         [else (call-state-with c [status 'denied] [words (get "words")])])))
                   (remq r (state-requests s)) (entry-time e))
                 [cancelled? (or (state-cancelled? s) (equal? (get "value") "stop"))]))]
         [else s])]
      [("hidden")
       (let* ([ids (items (get "records"))] [shown (without-hidden (state-items s) ids)])
         (when (state-open? s) (misfit "the session is working"))
         (for-each
           (lambda (id)
             (unless (exists (lambda (i) (equal? (item-source i) id)) (state-items s))
               (misfit "is not shown to the model" id)))
           ids)
         (state-with s [items shown] [calls '()] [owed? #f] [stale (and (state-context s) "hidden")]
           ;; The model answers what the user, a tool or work said, and not its
           ;; own words.
           [left?
            (and (state-owed-here? s)
                 (let ([last (find (lambda (i) (memq (item-kind i) '(user news result reply))) shown)])
                   (and last (not (eq? (item-kind last) 'reply)))))]))]
      [("plugin-data")
       (state-with s
         [data
          (cons (cons (get "name") (get "value"))
            (remp (lambda (d) (equal? (car d) (get "name"))) (state-data s)))])]
      [("cancel") (state-with s [cancelled? #t] [cut-off (get "limit")])]
      [("continue")
       (cond
         [(and (not (state-open? s)) (state-left? s) (not (state-halted s))
               (not (eq? (state-held was) 'move)))
          (state-with s [open? #t] [owed? #t] [left? #f] [failure #f] [tries 0] [steps 0] [cost 0]
            [resumes 0] [began (entry-time e)])]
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
      [("context-asked") (state-with s [wanted (get "how")] [words (get "instructions")])]
      [("summary-asked") (state-with s [moving body] [open? #t] [began (entry-time e)])]
      ;; What no call began is not of the turn that goes on meanwhile.
      [("work-ended")
       (let ([w (find-work was (get "work"))]) (if (and (state-open? s) w (not (work-begun w))) (add-cost s (get "spent")) s))]
      [("resumed")
       (let* ([resumes (+ (state-resumes s) (if (equal? (get "after") "crash") 1 0))] [import? (equal? (get "after") "import")]
              [s (if import? (with-calls-unjudged s (entry-time e)) s)])
         (state-with s [resumes resumes]
           [halted
            (cond
              [(equal? (get "after") "reboot") 'reboot]
              [import? (or (and (goes-on? s) 'import) (state-halted s))]
              [(>= resumes 2) 'crashes]
              [else (state-halted s)])]))]
      [("turn-ended")
       (check-settled)
       (close-turn s)]
      [("moved" "forked")
       (let ([s (state-with (close-turn s)
                  [borrowed? (or (state-borrowed? s) (and (get "parent") #t))])]
             [told (get "told")])
         (if told (add-items s (item-at (if (get "summary") 'left 'told) e told)) s))]
      [else s]))

  (define (parts-of pending ids)
    (map (lambda (id) (cons id (pending-parts (find (lambda (p) (equal? (pending-id p) id)) pending)))) ids))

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
      [(and type (not (in-tree? type)))
       (when (entry-parent e) (misfit "has no place in the tree" type))]
      [(equal? type "moved") (void)]
      [(and (not type) (not (entry-parent e))) (void)]
      [(not (equal? (entry-parent e) (state-end s)))
       (misfit "does not follow the end of the conversation" (entry-parent e))])
    (case type
      [("cancel") (check-turn) (unless (state-open? s) (misfit "no turn is open"))]
      ;; One that comes late must not take up a turn that was cancelled since,
      ;; nor ask the model where the user has moved to.
      [("continue") (check-turn)]
      [("answer")
       (unless (exists (lambda (r) (equal? (asked-id r) (get "request")))
                 (append (state-requests s) (state-questions s)))
         (misfit "nothing to answer" (get "request")))]
      [("turn-ended") (unless (state-open? s) (misfit "no turn is open"))]
      [("context-asked") (when (state-moving s) (misfit "the session is moving"))]
      [("summary-asked")
       (when (state-open? s) (misfit "the session is working"))
       (unless (state-context s) (misfit "there is nothing to summarise"))]
      [("moved")
       (unless (entry-parent e) (misfit "a move goes to a record"))
       ;; Once a summary was asked for, only that summary ends the wait.
       (when (if (state-moving s)
                 (or (state-cancelled? s)
                     ;; A plugin's summary was asked of no model.
                     (if (get "asked")
                         (not (and (equal? (state-asking s) "branch-summary")
                                   (equal? (get "asked") (state-asked s))))
                         (or (state-asking s) (not (get "summary"))))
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
      [context (state-context there)] [sections (state-sections there)]
      [agent-told (state-agent-told there)] [tools (state-tools there)] [effort (state-effort there)]
      [changes (state-changes there)] [items (state-items there)]
      [cut (state-cut there)] [stale (state-stale there)] [usage (state-usage there)]
      [window (state-window there)] [data (state-data there)] [shown (state-shown there)]
      [told (state-told there)] [own (state-own there)] [borrowed? (state-borrowed? there)]
      [owed? (state-owed? there)] [left? (state-left? there)] [calls (state-calls there)]
      [asked (state-asked there)] [asked-at (state-asked-at there)]))

  ;; What a path alone says, its entries oldest first. MESSAGE-PARTS gives the
  ;; parts of the user's message with an id.
  (define (branch-state path message-parts)
    (fold-left
      (lambda (s e)
        (state-with (advance-branch s s e (lambda (ids) (map (lambda (id) (cons id (message-parts id))) ids)))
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
    (and (equal? (context a) (context b)) (= (state-cut a) (state-cut b)) (equal? (state-stale a) (state-stale b))
         (same? (shown a) (shown b)))))
