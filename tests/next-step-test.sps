;;; What comes next, for random sequences of records, against a model that
;;; looks only at the list of records and knows nothing of the state.
;;; ROUNDS sequences are tried, beginning with the random seed SEED.
(import (chezscheme) (json) (ai) (only (ai format) make-reply-builder reply-origin-for begin-text!
    append-part! begin-tool-call! set-stop! set-usage! finish-reply! make-usage)
  (test) (chai engine json) (chai engine errors) (chai engine records)
  (chai engine state) (chai engine next-step))

(define (variable name default) (let ([v (getenv name)]) (if v (string->number v) default)))
(define rounds (variable "ROUNDS" 1500))
(define seed (variable "SEED" 1))

(define (chance n) (= 0 (random n)))
(define (pick l) (list-ref l (random (length l))))
(define-syntax must
  (syntax-rules () [(_ rule e) (unless e (raise (list 'broken rule)))]))

;;; ---------------------------------------------------------------- the list

(define-record-type saved (fields n type body id parent time))

(define records '())   ; latest first
(define state empty-state)
(define serial 0)
(define clock 0)   ; what each record says of the time, in seconds
(define by-id (make-hashtable string-hash string=?))

(define (forget!)
  (set! records '())
  (set! state empty-state)
  (hashtable-clear! by-id))

(define (the id) (hashtable-ref by-id id #f))
(define (type r) (saved-type r))
(define (typed? . types) (lambda (r) (member (type r) types)))
(define (get r . path) (apply json-ref (saved-body r) path))
(define (all . types) (filter (apply typed? types) records))
(define (latest . types) (find (apply typed? types) records))
(define (before r) (cdr (memq r records)))
(define-syntax as-of
  (syntax-rules ()
    [(_ list e) (let ([now records]) (set! records list) (let ([v e]) (set! records now) v))]))

(define (path-from id)   ; latest first
  (let loop ([id id] [path '()])
    (if id (loop (saved-parent (the id)) (cons (the id) path)) (reverse path))))
(define (placed? r) (or (saved-parent r) (string=? (type r) "created")))
(define (end) (let ([r (find placed? records)]) (and r (saved-id r))))
(define (path) (path-from (end)))
(define (on-path . types) (find (apply typed? types) (path)))

;; Of a type that only a later program knows.
(define (later? r) (string=? (type r) "from-later"))
(define (entry r)
  (make-entry (saved-n r) (saved-id r) (saved-parent r) (and (not (later? r)) (saved-type r)) (saved-body r) (saved-time r)))
(define (branch-at id)
  (branch-state (map entry (reverse (path-from id))) (lambda (id) (get (the id) "parts"))))

(define (add-at! type body parent)
  (set! clock (+ clock (random 100)))
  (let* ([body (string->json (json->string body))]
         [r (make-saved (+ 1 (length records)) type body (format "r~a" (+ serial 1)) parent clock)])
    (set! state (advance state (entry r) branch-at))
    (set! serial (+ serial 1))
    (set! records (cons r records))
    (hashtable-set! by-id (saved-id r) r)
    (hashtable-update! added type add1 0)
    (saved-id r)))
(define added (make-hashtable string-hash string=?))
(define (add! type body) (add-at! type body (and (in-tree? type) (not (string=? type "created")) (end))))
(define (try-at! type body parent)
  (guard (c [(session-error? c) #f]) (add-at! type body parent)))
(define (try! type body) (guard (c [(session-error? c) #f]) (add! type body)))

;;; ---------------------------------------------------------------- the model

(define (waiting)   ; oldest first
  (define gone
    (apply append
      (map (lambda (r) (items (or (get r "takes") (get r "messages"))))
           (all "model-started" "taken-back" "cancel" "answer"))))
  ;; One that takes another's place stands where that one stood.
  (define said
    (fold-left
      (lambda (queue r)
        (if (get r "replaces")
            (map (lambda (q) (if (equal? (saved-id q) (get r "replaces")) r q)) queue)
            (append queue (list r))))
      '() (reverse (all "user-message"))))
  (remp (lambda (r) (member (saved-id r) gone)) said))
(define (waits? r) (and (get r "waits") #t))
(define (starters) (remp waits? (waiting)))

(define ends-turn? (typed? "turn-ended" "moved" "forked"))
(define (this-turn)
  (let loop ([rest records])
    (if (or (null? rest) (ends-turn? (car rest))) '() (cons (car rest) (loop (cdr rest))))))
(define (in-turn type) (filter (typed? type) (this-turn)))
(define (cancelled?)
  (or (pair? (in-turn "cancel")) (exists (lambda (r) (and (equal? (get r "value") "stop") (get (the (get r "request")) "call") #t)) (in-turn "answer"))))
(define (moving?) (pair? (in-turn "summary-asked")))

(define (calls-of message)
  (if (and message (member (get message "reply" "stop") '("tool-calls" "length")))
      (let loop ([parts (items (get message "reply" "parts"))] [place 1])
        (cond
          [(null? parts) '()]
          [(equal? (json-ref (car parts) "type") "tool-call")
           (cons (format "c~a_~a" (get message "asked") place) (loop (cdr parts) (+ place 1)))]
          [else (loop (cdr parts) place)]))
      '()))
(define (result-of id) (find (lambda (r) (equal? (get r "call") id)) (all "tool-result")))
(define (started? id) (exists (lambda (r) (equal? (get r "call") id)) (all "tool-started")))
;; Until when this turn may go on, without the time that it waited for its
;; user; #f while it waits, or has no limit.
(define (deadline)
  (define turn (reverse (this-turn)))
  (define (waits? so-far)
    (let ([records so-far])
      (exists
        (lambda (r)
          (and (string=? (type r) "request") (get r "call") (not (asked-elsewhere? r so-far))
               (not (exists (lambda (x) (or (and (string=? (type x) "answer") (equal? (get x "request") (saved-id r)))
                                            (and (string=? (type x) "tool-result") (equal? (get x "call") (get r "call")))))
                      records))))
        records)))
  (let loop ([rest turn] [so-far '()] [began #f] [since #f])
    (if (null? rest)
        (and began (not since) (open?) (not (cancelled?)) (setting-now "minutes") (+ began (* 60 (setting-now "minutes"))))
        (let* ([r (car rest)] [so-far (cons r so-far)] [now? (waits? so-far)]
               [began
                (if (or (reopens? r) (and (not began) (member (type r) '("model-started" "summary-asked")))) (saved-time r) began)])
          (loop (cdr rest) so-far (if (and since began (not now?)) (+ began (- (saved-time r) since)) began)
            (and now? (or since (saved-time r))))))))

(define (unanswered) (remp result-of (calls-of (latest "message"))))
;; Those that a call of the last reply made.
(define (made-by-another? id) (exists (lambda (r) (and (get r "by") (equal? (get r "call") id))) (all "tool-started")))
(define (made)
  (let ([last (calls-of (latest "message"))])
    (map (lambda (r) (get r "call")) (filter (lambda (r) (member (get r "by") last)) (all "tool-started")))))
(define (unanswered-made) (remp result-of (made)))

;; Whether R is what was shown of a reply when the user stopped it.
(define (stopped-reply? r)
  (and (string=? (type r) "message-abandoned") (get r "reply") (equal? (get r "failure" "kind") "cancelled")
       (equal? (get (the (get r "asked")) "purpose") "reply")))

;; The model was asked for a reply on this path, and has not given one that
;; ends the matter.
(define (owed?)
  (let ([asked (find (lambda (r) (and (string=? (type r) "model-started") (equal? (get r "purpose") "reply")))
                 (path))])
    (and asked
         (let ([message (find (lambda (r)
                                (and (or (string=? (type r) "message") (stopped-reply? r))
                                     (equal? (get r "asked") (saved-id asked))))
                          (path))])
           (and (or (not message) (pair? (calls-of message)))
                (not (hidden-to-the-end? asked message)))))))

;; Whether after a removal nothing is left that the model could answer.
(define (hidden-to-the-end? asked message)
  (define since (as-of (path) (let loop ([rest records]) (if (eq? (car rest) (or message asked)) '() (cons (car rest) (loop (cdr rest)))))))
  (exists
    (lambda (r)
      (and (string=? (type r) "hidden")
           (let ([last (find (lambda (x) (memq (car x) '(user news result reply))) (reverse (sent (saved-id r))))])
             (or (not last) (eq? (car last) 'reply)))))
    since))

(define (ended-badly? r)
  (and (string=? (type r) "turn-ended") (not (member (get r "reason") '("done" "cancelled")))))

;; What waited when a turn ended badly still waits, and nobody has said since
;; that it may go on: #f, a-move when it was sent for the place that the move
;; would have gone to, or a-turn.
(define (held-by-an-end)
  (let loop ([rest records])
    (define (earlier) (loop (cdr rest)))
    (if (null? rest)
        #f
        (case (type (car rest))
          [("turn-ended")
           (and (ended-badly? (car rest)) (pair? (as-of rest (starters)))
                (if (and (as-of (cdr rest) (moving?)) (not (eq? (earlier) 'a-turn))) 'a-move 'a-turn))]
          ;; Another move takes the place of one that failed.
          [("moved" "summary-asked") (and (or (string=? (type (car rest)) "summary-asked") (pair? (as-of rest (starters)))) (eq? (earlier) 'a-turn) 'a-turn)]
          [("forked" "continue") #f]
          [("taken-back") (and (pair? (as-of rest (starters))) (earlier))]
          [else (earlier)]))))
(define (held-by-a-move?) (eq? (held-by-an-end) 'a-move))

(define (import? r) (and (string=? (type r) "resumed") (equal? (get r "after") "import")))
;; What was asked there is nothing to whoever has the session now, but for what
;; a tool that runs asks.
(define (asked-elsewhere? r records)
  (and (not (and (get r "call") (equal? (get r "kind") "question")))
       (exists (lambda (i) (and (import? i) (> (saved-n i) (saved-n r)))) records)))
(define (goes-on-by-itself?)
  (or (open?) (pair? (starters)) (news-wakes?)
      (let ([r (find (typed? "context-asked" "context-opened" "turn-ended" "moved" "forked") records)])
        (and r (string=? (type r) "context-asked")))))

(define (held-by-the-end-of-an-engine?)
  (let loop ([rest (reverse records)] [crashes 0] [held? #f])
    (if (null? rest)
        held?
        (case (type (car rest))
          [("resumed")
           (let ([crashes (if (equal? (get (car rest) "after") "crash") (+ crashes 1) crashes)])
             (loop (cdr rest) crashes
               (or held? (equal? (get (car rest) "after") "reboot") (>= crashes 2)
                   (and (import? (car rest)) (as-of (before (car rest)) (goes-on-by-itself?))))))]
          [("message" "tool-result") (loop (cdr rest) 0 held?)]
          [("turn-ended" "moved" "forked") (loop (cdr rest) 0 #f)]
          [("continue") (loop (cdr rest) 0 #f)]
          [else (loop (cdr rest) crashes held?)]))))
(define (held?) (or (held-by-an-end) (held-by-the-end-of-an-engine?)))
(define (unanswered-questions)   ; oldest first
  (as-of (since-the-fork)
    (let ([answered (map (lambda (r) (get r "request")) (all "answer"))])
      (remp (lambda (r) (or (get r "call") (asked-elsewhere? r records) (member (saved-id r) answered))) (reverse (all "request"))))))
;; Nothing is asked of a model before these have their answers.
(define (held-by-a-question?) (exists (lambda (r) (get r "holds")) (unanswered-questions)))
(define (stopped?) (or (held-by-the-end-of-an-engine?) (and (held-by-an-end) (not (moving?)))))

;; Whether R is a continue that takes up a turn that had ended.
(define (reopens? r)
  (and (string=? (type r) "continue")
       (as-of (before r)
         (and (not (open?)) (owed?) (not (held-by-a-move?)) (not (held-by-the-end-of-an-engine?))))))
(define (open?)
  (exists (lambda (r) (or (member (type r) '("model-started" "summary-asked")) (reopens? r))) (this-turn)))
;; Whether this turn has to end with a reply, and is not only a compaction.
(define (reply-turn?)
  (exists
    (lambda (r)
      (or (and (string=? (type r) "model-started") (equal? (get r "purpose") "reply"))
          (reopens? r)))
    (this-turn)))

;; What the model is sent at a record: (KIND ID SOURCE) of each piece, oldest
;; first, as items have them.
(define (sent id)
  (let loop ([rest (reverse (path-from id))] [found '()])
    (if (null? rest)
        (reverse found)
        (let ([r (car rest)])
          (define (with . kinds)
            (with-sources (map (lambda (k) (cons k (saved-id r))) kinds)))
          (define (with-sources pieces)
            (loop (cdr rest)
              (append (reverse (map (lambda (p) (list (car p) (saved-id r) (cdr p))) pieces)) found)))
          (case (type r)
            [("context-opened")
             (let ([left (remp (lambda (x) (eq? (car x) 'effort)) (reverse found))] [kept (get r "kept")])
               (loop (cdr rest)
                 (reverse (if kept (memp (lambda (x) (equal? (cadr x) kept)) left) left))))]
             [("model-started")
              (if (equal? (get r "purpose") "reply")
                  (with-sources (map (lambda (m) (cons 'user m)) (items (get r "takes"))))
                  (with))]
             [("work-told") (with 'news)]
             [("hidden") (loop (cdr rest) (without (items (get r "records")) found))]
            [("message") (with 'reply)]
            [("message-abandoned")
             (if (stopped-reply? r) (with 'reply) (with))]
            [("tool-result") (if (made-by-another? (get r "call")) (with) (with 'result))]
            [("instruction") (with 'instruction)]
            [("effort-changed") (with 'effort)]
            [("moved" "forked")
             (cond [(not (get r "told")) (with)] [(get r "summary") (with 'left)] [else (with 'told)])]
            [else (with)])))))

;; What is left of pieces without the records IDS.
(define (without ids pieces)
  (define replies
    (map (lambda (id) (get (the id) "asked")) (filter (lambda (id) (string=? (type (the id)) "message")) ids)))
  (define (of-a-reply? r)
    (exists (lambda (asked) (starts-with? (get r "call") (string-append "c" asked "_"))) replies))
  (remp
    (lambda (piece)
      (if (eq? (car piece) 'result) (of-a-reply? (the (cadr piece))) (member (caddr piece) ids)))
    pieces))
(define (starts-with? text part)
  (and (>= (string-length text) (string-length part)) (string=? (substring text 0 (string-length part)) part)))

(define (rests? id)
  (let ([path (path-from id)])
    (for-all
      (lambda (call)
        (exists (lambda (r) (and (string=? (type r) "tool-result") (equal? (get r "call") call))) path))
      (append (made-on path) (apply append (map calls-of (filter (typed? "message") path)))))))
(define (made-on path)
  (map (lambda (r) (get r "call")) (filter (lambda (r) (and (get r "by") (string=? (type r) "tool-started"))) path)))

(define (output-spent)
  (define (output r)
    (+ (or (get r "reply" "usage" "output") 0) (or (get r "usage" "output") 0)
      (apply + (map (lambda (e) (json-ref e "output")) (items (get r "spent"))))))
  (let loop ([rest records] [sum 0])
    (if (or (null? rest) (string=? (type (car rest)) "forked")) sum (loop (cdr rest) (+ sum (output (car rest)))))))

(define (steps-taken)
  (let loop ([rest (this-turn)] [n 0])
    (cond
      [(null? rest) n]
      [(string=? (type (car rest)) "message") (loop (cdr rest) (+ n 1))]
      [(reopens? (car rest)) n]
      [else (loop (cdr rest) n)])))

;; Every reply costs 1, and what was spent for a call counts with its result.
(define (cost-taken)
  (let loop ([rest (this-turn)] [cost (steps-taken)])
    (if (or (null? rest) (reopens? (car rest)))
        cost
        (loop (cdr rest)
          (if (and (member (type (car rest)) '("tool-result" "work-ended")) (as-of (before (car rest)) (open?))
                 (not (and (string=? (type (car rest)) "work-ended") (begun-by-none (get (car rest) "work")))))
              (+ cost (apply + (map (lambda (e) (or (json-ref e "cost") 0)) (items (get (car rest) "spent")))))
              cost)))))

;; The record of work that no call began, or #f.
(define (begun-by-none w) (find (lambda (r) (equal? (get r "work") w)) (all "work-begun")))
(define (result-with-work w) (find (lambda (r) (equal? (get r "work") w)) (all "tool-result")))

;; Work: what goes on, what has become of it that this branch was not told,
;; and whether that starts a turn.
(define (since-the-fork) (let loop ([rest records]) (if (or (null? rest) (string=? (type (car rest)) "forked")) '() (cons (car rest) (loop (cdr rest))))))
(define (running)
  (as-of (since-the-fork)
    (let ([ended (map (lambda (r) (get r "work")) (all "work-ended"))])
      (remp (lambda (w) (member w ended))
        (map (lambda (r) (get r "work")) (filter (lambda (r) (get r "work")) (reverse (all "tool-result" "work-begun"))))))))
(define (untold-news)
  (define path-now (path))
  (define (on-this-path? type name value)
    (exists (lambda (r) (and (string=? (saved-type r) type) (equal? (get r name) value))) path-now))
  (define ended (as-of (since-the-fork) (map (lambda (r) (get r "work")) (all "work-ended"))))
  ;; What no call began is told once, on whatever branch.
  (define (to-tell? r begun)
    (and (not (equal? (get begun "end") "shown")) (not (exists (lambda (t) (equal? (get t "news") (saved-id r))) (all "work-told")))))
  (filter
    (lambda (r)
      (define begun (as-of (since-the-fork) (begun-by-none (get r "work"))))
      (if begun
          (to-tell? r begun)
          (and (on-this-path? "tool-result" "work" (get r "work")) (not (on-this-path? "work-told" "news" (saved-id r)))
               (or (string=? (type r) "work-ended") (not (member (get r "work") ended))))))
    (reverse (as-of (since-the-fork) (all "work-ended" "work-asked")))))
(define (news-wakes?)
  ;; What the user stopped, or has to look into, waits for him.
  (define (starts-a-turn? r)
    (let ([begun (as-of (since-the-fork) (begun-by-none (get r "work")))]) (or (not begun) (equal? (get begun "end") "starts-turn"))))
  (define (any?)
    (exists (lambda (r) (and (not (member (get r "outcome") '("cancelled" "unknown"))) (starts-a-turn? r))) (untold-news)))
  (let loop ([rest records])
    (if (null? rest)
        (any?)
        (case (type (car rest))
          [("forked") (any?)]
          [("model-started") (if (equal? (get (car rest) "purpose") "reply") (any?) (loop (cdr rest)))]
          [("turn-ended") (and (equal? (get (car rest) "reason") "done") (loop (cdr rest)))]
          ;; He is where he went to say something.
          [("moved") #f]
          [else (loop (cdr rest))]))))

;; A setting of the session's: what was chosen since the agent was, what the
;; agent has, what was chosen before, and what was configured.
(define (chosen-layer? r) (not (equal? (get r "layer") "configured")))
(define (setting name)
  (define (names? r) (assoc name (get r "settings")))
  (let ([settings (all "settings")])
    (define agent (find (lambda (r) (and (chosen-layer? r) (assoc "agent" (get r "settings")))) settings))
    (define chosen (find (lambda (r) (and (chosen-layer? r) (names? r))) settings))
    (define since? (and chosen (or (not agent) (>= (saved-n chosen) (saved-n agent)))))
    (or (and since? (get chosen "settings" name)) (and agent (not (string=? name "name")) (get agent "settings" "agent" name))
        (and chosen (get chosen "settings" name))
        (let ([configured (find (lambda (r) (and (not (chosen-layer? r)) (names? r))) settings)])
          (and configured (get configured "settings" name))))))
;; That of the message which began the turn, or begins the next, comes first.
(define (setting-now name)
  (define own
    (cond
      [(open?)
       (let ([asked (find (lambda (r) (and (string=? (type r) "model-started") (equal? (get r "purpose") "reply"))) (path))])
         (and asked (get asked "settings")))]
      [(pair? (starters)) (get (car (starters)) "settings")]
      [else #f]))
  (or (json-ref own name) (setting name)))

;;; ---------------------------------------------------------------- the rules

(define (check-state!)
  (must 'held (eq? (and (held?) #t) (and (or (state-held state) (state-halted state)) #t)))
  (must 'stopped (eq? (and (stopped?) #t) (and (state-stopped? state) #t)))
  (must 'waiting (equal? (map pending-id (state-pending state)) (map saved-id (waiting))))
  (must 'the-model-is-sent-the-branch-and-no-more
    (equal? (sent (end))
      (map (lambda (i) (list (item-kind i) (item-id i) (item-source i)))
           (remp (lambda (i) (eq? (item-kind i) 'tools)) (reverse (state-items state))))))
  (must 'context
    (equal? (let ([c (on-path "context-opened")]) (and c (saved-id c)))
      (and (state-context state) (context-id (state-context state)))))
  (must 'plugin-data
    (equal? (let ([d (on-path "plugin-data")]) (and d (get d "value")))
      (let ([d (assoc "p" (state-data state))]) (and d (cdr d)))))
  (must 'usage
    (equal? (let ([m (on-path "message" "context-opened")]) (and m (get m "reply" "usage" "output")))
      (json-ref (state-usage state) "output")))
  (must 'name
    (equal? (setting "name") (state-setting state "name")))
  (for-each
    (lambda (name) (must 'settings (equal? (setting-now name) (state-setting state name))))
    '("steps" "model" "steering" "follow-ups"))
  (must 'works (equal? (running) (map work-name (state-works state))))
  (must 'news (equal? (map saved-id (untold-news)) (map news-id (untold state))))
  (must 'wakes (eq? (news-wakes?) (and (waking-news? state) #t)))
  (must 'deadline (equal? (deadline) (state-deadline state)))
  (must 'children
    (equal? (map (lambda (w) (if (begun-by-none w) (let ([r (started-work w)]) (and r (get r "child"))) (get (result-with-work w) "child"))) (running))
      (map work-child (state-works state))))
  (must 'work-that-was-started
    (equal? (map (lambda (w) (and (started-work w) #t)) (filter begun-by-none (running)))
      (map (lambda (w) (eq? (call-state-status (begun-call (work-begun w))) 'started)) (filter work-begun (state-works state)))))
  (must 'questions
    (equal? (map asked-id (state-questions state))
      (map saved-id (unanswered-questions))))
  (let ([l (latest "label")])
    (must 'label
      (equal? (and l (get l "text"))
        (and l (cond [(assoc (get l "on") (state-labels state)) => cdr] [else #f])))))
  (must 'offered
    (= (let ([o (latest "tools-offered")]) (if o (length (items (get o "tools"))) 0))
       (length (apply append (map cdr (state-offered state))))))
  (must 'spent (= (output-spent) (apply + (map (lambda (e) (list-ref e 4)) (state-spent state)))))
  (must 'one-result-for-a-call
    (let ([calls (map (lambda (r) (get r "call")) (all "tool-result"))])
      (for-all (lambda (id) (= 1 (length (filter (lambda (c) (equal? c id)) calls)))) calls)))
  (must 'turn-number (= (state-turn state) (+ 1 (length (filter ends-turn? records)))))
  (must 'open (eq? (and (state-open? state) #t) (and (open?) #t)))
  (must 'owed (eq? (and (state-owed-here? state) #t) (and (owed?) #t))))

(define (check-calls! steps names)
  (define (id-of step) (call-state-id (cadr step)))
  (define (approval-open? id)
    (exists
      (lambda (r)
        (and (equal? (get r "call") id) (equal? (get r "kind") "approval") (not (asked-elsewhere? r records))
             (not (exists (lambda (a) (equal? (get a "request") (saved-id r))) (all "answer")))))
      (all "request")))
  (must 'calls-first (for-all (lambda (n) (memq n '(check start settle cancel finish))) names))
  (must 'only-the-unanswered
    (for-all (lambda (s) (member (id-of s) (append (unanswered) (if (cancelled?) (unanswered-made) '())))) steps))
  (must 'one-that-is-alone-runs-alone
    (or (cancelled?) (not (exists (lambda (s) (equal? (call-state-name (cadr s)) "x")) steps)) (= 1 (length steps))))
  (for-each
    (lambda (s)
      (must 'what-was-started-is-only-asked-after
        (eq? (and (memq (car s) '(settle cancel)) #t) (and (started? (id-of s)) #t)))
      (when (equal? (get (latest "message") "reply" "stop") "length")
        (must 'a-cut-call-never-runs (eq? (car s) 'finish)))
      (when (cancelled?)
        (must 'nothing-starts-in-a-cancelled-turn (memq (car s) '(cancel finish)))))
    steps)
  (unless (or (stopped?) (cancelled?))
    (must 'each-call-moves-or-waits-for-an-answer
      (or (exists (lambda (c) (equal? (call-state-name c) "x")) (open-calls state))
          (for-all (lambda (id) (or (exists (lambda (s) (equal? (id-of s) id)) steps) (approval-open? id)))
            (unanswered))))))

(define (check-step! s)
  (define (steer? r) (equal? (get r "mode") "steer"))
  (define one-steer? (equal? (setting-now "steering") "one-at-a-time"))
  (define (joining)
    (let ([steers (filter steer? (waiting))]) (if (and one-steer? (pair? steers)) (list (car steers)) steers)))
  ;; Those that go with the first, when the user wants follow-ups together.
  (define (alike)
    (if (equal? (setting-now "follow-ups") "all")
        (let loop ([rest (remp steer? (cdr (starters)))])
          (if (and (pair? rest) (equal? (get (car rest) "settings") (get (car (starters)) "settings")))
              (cons (car rest) (loop (cdr rest)))
              '()))
        '()))
  (define (beginning)
    (define first (and (pair? (starters)) (car (starters))))
    (define taken
      (append (filter waits? (waiting)) (if first (list first) '()) (if (and first (not (steer? first))) (alike) '())
        (if one-steer? '() (filter steer? (starters)))))
    (filter (lambda (r) (memq r taken)) (waiting)))
  (define (at-the-limit?)
    (let ([steps (setting-now "steps")] [cost (setting-now "cost")])
      (or (and steps (>= (steps-taken) steps)) (and cost (>= (cost-taken) cost)))))
  (case (car s)
    [(open-context) (must 'a-question-comes-before-a-context (or (not (held-by-a-question?)) (equal? (cadr s) "reload")))]
    [(ask)
     (must 'the-question-comes-first (not (held-by-a-question?)))
     (must 'context-first (on-path "context-opened"))
     (must 'takes
       (equal? (cadr s)
         (map saved-id
           (if (open?) (joining) (beginning)))))
     (must 'tells-all-the-news (equal? (map news-id (caddr s)) (map saved-id (untold-news))))
     (must 'nothing-is-hidden-from-the-old-context
       (not (on-path-after "hidden" "context-opened")))
     (must 'something-to-answer (or (pair? (cadr s)) (news-wakes?) (and (owed?) (reply-turn?))))
     (must 'within-the-limit (not (at-the-limit?)))]
    [(summarize-branch) (must 'moves-only-when-asked (and (moving?) (not (cancelled?))))]
    [(idle) (must 'idle-with-nothing-left (and (null? (starters)) (not (news-wakes?)) (not (open?))))]
    [(end-turn)
     (let ([cancel (find (lambda (r) #t) (in-turn "cancel"))])
       (must 'cancelled-when-cancelled (eq? (and (or (equal? (cadr s) "cancelled") (equal? (caddr s) "too late")) #t) (cancelled?)))
       (when (and cancel (get cancel "limit")) (must 'its-time-was-up (equal? (cdr s) '("limit" "too late")))))
     (when (member (cadr s) '("done" "cut"))
       (must 'done-means-answered (or (tool-ended-it?) (not (and (reply-turn?) (owed?)))))
       (must 'no-news-is-left (not (news-wakes?)))
       (must 'no-steer-is-left (null? (filter steer? (waiting)))))
     (when (and (equal? (cadr s) "limit") (not (cancelled?))) (must 'the-limit (at-the-limit?)))]
    [else (void)]))

(define (tool-ended-it?)
  (exists (lambda (r) (and (get r "ends-turn") (member (get r "call") (calls-of (latest "message"))))) (all "tool-result")))
(define (on-path-after type other)
  (let ([r (on-path type other)]) (and r (string=? (saved-type r) type))))

(define (check!)
  (define steps (next-step state))
  (define names (map car steps))
  (check-state!)
  (when (pair? (unanswered)) (check-calls! steps names))
  (for-each check-step! steps)
  (when (and (moving?) (not (stopped?)))
    (must 'the-move-comes-first
      (for-all (lambda (n) (memq n '(summarize-branch end-turn cut-vendor-data))) names)))
  (let ([unknown (filter
                   (lambda (r)
                     (and (equal? (get r "outcome") "unknown") (member (get r "call") (calls-of (latest "message")))))
                   (all "tool-result"))])
    (when (and (pair? unknown) (open?) (null? (unanswered)) (not (cancelled?))
               (not (exists (typed? "continue" "model-started" "moved" "forked" "turn-ended")
                      (as-of records (let loop ([rest records]) (if (memq (car rest) unknown) '() (cons (car rest) (loop (cdr rest)))))))))
      (must 'unknown-stops (null? steps))))
  (when (null? steps)
    (must 'whoever-waits-waits-for-somebody
      (or (stopped?) (state-unknown? state) (pair? (state-requests state)) (pair? (unanswered-made)) (held-by-a-question?))))
  steps)

;;; ---------------------------------------------------------------- what happens

(define usage-given 0)
(define (reply-json calls stop)
  (let ([b (make-reply-builder (make-origin-of) (lambda (event) (void)))])
    (begin-text! b 0)
    (append-part! b 0 "text of some length")
    (for-each (lambda (i) (begin-tool-call! b (+ i 1) "call_0" (pick '("bash" "x"))) (append-part! b (+ i 1) "{}"))
      (iota calls))
    (set-usage! b (make-usage 1 #f #f (+ 1 (random 50)) #f #f))
    (set-stop! b stop "s")
    (append (message->json (finish-reply! b)) '(("cost" . 1)))))
(define make-origin-of
  (let ([origin #f])
    (lambda ()
      (unless origin
        (complete
          (make-provider "p"
            (lambda (request)
              (set! origin (reply-origin-for "p" request))
              (let ([b (make-reply-builder origin (lambda (event) (void)))])
                (set-stop! b 'end "s")
                (finish-reply! b))))
          "m" (list (user-message "x"))))
      origin)))

(define (failure kind) `(("kind" . ,kind) ("message" . "m")))

(define parts '#((("type" . "text") ("text" . "t"))))

;; What a client may do at any moment.
(define (disturb!)
  (case (random 10)
    [(0 1)
     (let ([mode (pick '("steer" "follow-up"))])
       (add! "user-message"
         `(("parts" . ,parts) ("mode" . ,mode) ("origin" . (("kind" . "user")))
           ,@(if (chance 5) '(("waits" . #t)) '())
           ,@(if (and (string=? mode "follow-up") (chance 4)) `(("settings" . ,(pick '((("steps" . 2)) (("model" . "own")))))) '())
           ,@(if (and (chance 4) (pair? (waiting))) `(("replaces" . ,(saved-id (pick (waiting))))) '()))))]
    [(2)
     (when (pair? (state-pending state))
       (try! "taken-back" `(("messages" . ,(vector (pending-id (pick (state-pending state))))))))]
    [(3)
     (when (chance 2)
       (try! "cancel"
         `(("turn" . ,(+ (state-turn state) (pick '(0 0 -1 1)))) ,@(if (chance 4) '(("limit" . "too late")) '())
           ("messages" . ,(list->vector (map pending-id (state-pending state)))))))]
    [(4)
     (let ([requests (append (state-requests state) (state-questions state))])
       (try! "answer"
         (let ([value (pick '("allow" "allow" "deny" "deny" "stop"))])
           `(("request" . ,(if (pair? requests) (asked-id (pick requests)) "r3"))
             ("value" . ,value)
             ,@(if (string=? value "stop") `(("messages" . ,(list->vector (map saved-id (waiting))))) '())))))]
    [(5) (try! "continue" `(("turn" . ,(+ (state-turn state) (pick '(0 0 0 -1))))))]
    [(6)
     (case (random 4)
       [(0)
        (add! "tools-offered"
          `(("client" . "c")
            ("tools" . ,(pick '(#() #((("name" . "x") ("description" . "d") ("client" . "c"))))))))]
       [(1)
        (add! "settings"
          `(("layer" . ,(pick '("chosen" "chosen" "configured")))
            ("settings" .
              ,(pick
                 `((("name" . ,(format "n~a" serial))) (("steps" . ,(+ 1 (random 3)))) (("steps" . null)) (("cost" . ,(pick '(2 null))))
                   (("steering" . ,(pick '("all" "one-at-a-time")))) (("follow-ups" . ,(pick '("all" "one-at-a-time"))))
                   (("model" . ,(format "m~a" serial))) (("minutes" . ,(pick '(1 5 null)))))))))
        (when (chance 3)
          (add! "settings"
            `(("layer" . "chosen")
              ("settings" .
                (("agent" . ,(pick `(() (("name" . "a")) (("name" . "b") ("model" . "of-b") ("steps" . 4)))))
                 ,@(pick '(() (("steps" . 5)))))))))]
       [(2) (add! "label" `(("on" . ,(saved-id (pick records))) ,@(pick '(() (("text" . "l"))))))]
       [else
        (case (random 4)
          [(0) (add! "plugin-data" `(("name" . "p") ("value" . ,serial)))]
          [(1)
           (add! "work-begun"
             `(("work" . ,(format "bash-~a" serial)) ("call" . ,(format "w~a" serial)) ("tool" . "bash") ("arguments" . (("command" . "ls")))
               ("origin" . (("kind" . "user"))) ("end" . ,(pick '("starts-turn" "joins-next" "shown")))))
           (when (chance 2) (start-work!))]
          [(2) (add-at! "from-later" '(("x" . 1)) (pick (list #f (end))))]
          [else (add! "request" `(("kind" . "trust") ("text" . "?") ,@(if (chance 2) '(("holds" . #t)) '())))])])]
    [(7) (when (chance 3) (try! "context-asked" `(("how" . ,(pick '("summary" "reload"))))))]
    [(8)
     (case (random 5)
       [(0) (add! "resumed" `(("after" . ,(pick '("crash" "crash" "stop" "reboot" "import")))))]
       [(1) (if (chance 2) (ask-parent!) (start-work!))]
       [else (end-work!)])]
    [(9)
     ;; What is in the tree and shown: a message by its own id.
     (let ([shown (filter (lambda (i) (memq (item-kind i) '(user reply))) (state-items state))])
       (when (pair? shown)
         (let ([i (pick shown)])
           (unless (string=? (type (the (item-source i))) "message-abandoned")
             (try! "hidden" `(("records" . ,(vector (item-source i)))))))))]
    [else (void)]))

(define (started-work w) (find (lambda (r) (equal? (get r "work") w)) (all "work-started")))
(define (start-work!)
  (let ([works (filter begun-by-none (running))])
    (when (pair? works)
      (add! "work-started" `(("work" . ,(pick works)) ("data" . (("x" . ,serial))) ("locks" . #("f")) ,@(pick '(() (("child" . "c")))))))))
(define (ask-parent!)
  (let ([works (remp begun-by-none (running))])
    (when (pair? works) (add! "work-asked" `(("work" . ,(pick works)) ("request" . "q") ("questions" . #()))))))
(define (end-work!)
  (when (pair? (running))
    (add! "work-ended"
      `(("work" . ,(pick (running))) ("outcome" . ,(pick '("done" "failed" "cancelled" "unknown"))) ("parts" . ,parts)
        ,@(if (chance 3) '(("spent" . #((("provider" . "p") ("model" . "m") ("uncached" . 1) ("output" . 3) ("cost" . 1))))) '())))))

(define (moved-body summary)
  `(("from" . ,(end))
    ,@(cond
        [summary
         `(("summary" . ,summary) ("asked" . ,(state-asked state)) ("told" . "left behind")
           ("usage" . (("output" . 5))))]
        [else (pick '(() (("told" . "back"))))])))

(define moves 0)
(define forks 0)
(define refused 0)

(define (move!)
  (let* ([to (saved-id (pick (filter placed? records)))]
         [able? (and (rests? to) (not (open?)))] [old (sent to)] [queue (map saved-id (waiting))])
    (if (and able? (chance 3) (on-path "context-opened"))
        (add! "summary-asked" `(("to" . ,to)))
        (let ([done (try-at! "moved" (moved-body #f) to)])
          (must 'moves-when-it-can (eq? (and done #t) (and able? #t)))
          (cond
            [done
             (set! moves (+ moves 1))
             (must 'the-place-is-as-it-was
               (equal? old (remp (lambda (x) (equal? (cadr x) done)) (sent (end)))))
             (must 'the-queue-stays (equal? queue (map pending-id (state-pending state))))]
            [else (set! refused (+ refused 1))])))))

;; Goes on in a copy of one branch.
(define (fork!)
  (let* ([at (saved-id (pick (filter placed? records)))] [branch (path-from at)]
         [old (sent at)])
    (when (rests? at)
      (let* ([taken (apply append (map (lambda (r) (items (get r "takes"))) branch))]
             [ids (append taken (map saved-id branch))]
             [copied
              (filter
                (lambda (r)
                  (or (member (saved-id r) ids) (member (type r) '("settings" "tools-offered"))
                      (and (string=? (type r) "label") (member (get r "on") ids))))
                (reverse records))]
             [numbered
              (map (lambda (r n)
                     (make-saved n (type r) (without-fields (saved-body r) '("replaces" "messages")) (saved-id r) (saved-parent r) (saved-time r)))
                copied
                (map add1 (iota (length copied))))])
        (set! forks (+ forks 1))
        (set! serial (+ serial 1))
        (set! records
          (cons
            (make-saved (+ 1 (length numbered)) "forked" '(("from" . "s")) (format "r~a" serial) at clock)
            (reverse numbered)))
        (hashtable-clear! by-id)
        (for-each (lambda (r) (hashtable-set! by-id (saved-id r) r)) records)
        (set! state (read-back))
        (must 'a-fork-is-the-branch (equal? old (sent (end))))
        (must 'a-fork-has-no-queue (null? (state-pending state)))))))

(define (read-back)
  (let loop ([rest records] [after '()])
    (cond
      [(null? rest) (state-from-records '() (map entry after) branch-at (lambda (e read) (read)))]
      [(member (type (car rest)) '("moved" "forked"))
       (state-from-records (map entry (reverse (cdr rest))) (map entry (cons (car rest) after)) branch-at
         (lambda (e read) (read)))]
      [else (loop (cdr rest) (cons (car rest) after))])))

(define (result! id kind)
  (try! "tool-result"
    `(("call" . ,id) ("name" . "bash") ("outcome" . ,kind) ("parts" . ,parts)
      ,@(if (string=? kind "running")
            `(("work" . ,(format "bash-~a" serial)) ,@(if (chance 2) `(("child" . ,(format "s~a" serial))) '()))
            '())
      ,@(if (and (string=? kind "done") (chance 8)) '(("ends-turn" . #t)) '())
      ,@(if (chance 6)
            `(("spent" . #((("provider" . "p") ("model" . "m") ("uncached" . 1) ("output" . 3) ("cost" . ,(pick '(0 1)))))))
            '()))))
(define (outcome) (pick '("done" "done" "done" "failed" "unknown" "not-run" "running")))
;; What a call makes ends before it does.
(define (end-made!) (for-each (lambda (id) (try! "tool-result" `(("call" . ,id) ("name" . "y") ("outcome" . "done") ("parts" . ,parts)))) (unanswered-made)))

(define (ask! purpose takes news)
  (define reply? (string=? purpose "reply"))
  (when (and reply? (chance 4)) (add! "instruction" '(("text" . "told"))))
  (when (and reply? (chance 6)) (add! "effort-changed" '(("effort" . "high"))))
  (when (and reply? (chance 6))
    (add! "tools-changed" '(("added" . #((("name" . "x") ("description" . "d") ("alone" . #t)))) ("removed" . #()))))
  (for-each
    (lambda (n) (add! "work-told" `(("work" . ,(news-work n)) ("news" . ,(news-id n)) ("parts" . ,parts))))
    news)
  (let ([asked
         (add! "model-started"
           `(("purpose" . ,purpose) ("takes" . ,(list->vector takes)) ("window" . ,(pick '(30 1000 1000)))
             ,@(if (null? (turn-settings state)) '() `(("settings" . ,(turn-settings state))))))])
    (when (chance 3) (disturb!))
    ;; Three times in ten the engine ends here.
    (case (random 10)
      [(0 1 2) (void)]
      [(3 4)
       (add! "message-abandoned"
         `(("asked" . ,asked) ,@(if (chance 2) `(("reply" . ,(reply-json 0 'end))) '())
           ,@(if (state-cancelled? state)
                 `(("failure" . ,(failure "cancelled")))
                 (pick
                   `((("failure" . ,(failure "server")) ("retry-at" . 1))
                     (("failure" . ,(failure "authentication"))) (("failure" . ,(failure "refusal")))
                     (("failure" . ,(failure "too-long"))) (("failure" . ,(failure "vendor-data"))))))))]
      [else
       (cond
         [reply?
          (add! "message"
            `(("asked" . ,asked) ("reply" . ,(reply-json (random 4) (pick '(end end end length))))))]
         [(string=? purpose "summary")
          (add! "context-opened"
            `(("why" . "compaction") ("sections" . #()) ("tools" . ,tools) ("summary" . "s")
              ("usage" . (("output" . 7))) ("kept" . ,(pick (places-to-keep-from state)))))]
         [else
          (let ([to (json-ref (state-moving state) "to")])
            (if (state-cancelled? state)
                (must 'no-move-after-a-cancel (not (try-at! "moved" (moved-body "s") to)))
                (add-at! "moved" (moved-body "s") to)))])])))

;; Of the two that replies call, x may not run beside others.
(define tools '#((("name" . "bash") ("description" . "d")) (("name" . "x") ("description" . "d") ("alone" . #t))))

(define (act! step)
  (define (call) (call-state-id (cadr step)))
  (define (start!) (add! "tool-started" `(("call" . ,(call)) ("data" . ()) ("locks" . #()))))
  (define (request! kind) (add! "request" `(("call" . ,(call)) ("kind" . ,kind) ("text" . "?"))))
  (case (car step)
    [(idle) (void)]
    [(open-context) (add! "context-opened" `(("why" . ,(cadr step)) ("sections" . #()) ("tools" . ,tools)))]
    [(ask) (ask! "reply" (cadr step) (caddr step))]
    [(summarize) (ask! "summary" '() '())]
    [(summarize-branch) (ask! "branch-summary" '() '())]
    [(cut-vendor-data) (add! "vendor-data-cut" '())]
    [(check)
     (case (random 5)
       [(0) (request! "approval")]
       [(1) (result! (call) (outcome))]
       [(2) (request! "question")]
       [else (start!)])]
    [(start) (start!)]
    [(settle)
     (cond
       [(chance 4)
        (add! "tool-started"
          `(("call" . ,(format "~a.~a" (call) (+ serial 1))) ("by" . ,(call)) ("name" . "y") ("arguments" . (("a" . 1)))
            ("data" . ()) ("locks" . #())))]
       [(exists (lambda (id) (starts-with? id (string-append (call) "."))) (unanswered-made))
        (must 'what-it-made-ends-first (not (result! (call) "done")))
        (end-made!)]
       [(chance 2) (result! (call) (outcome))])]
    [(cancel)
     (when (chance 2)
       (unless (call-state-by (cadr step)) (end-made!))
       (result! (call) (pick '("cancelled" "done"))))]
    [(finish) (when (find (lambda (c) (string=? (call-state-id c) (call))) (open-calls state)) (result! (call) (caddr step)))]
    [(end-turn) (add! "turn-ended" `(("turn" . ,(state-turn state)) ("reason" . ,(cadr step))))]))

;; Left alone, with a user who answers and says to go on, it comes to rest.
(define (settle!)
  (let loop ([k 0])
    (let ([steps (check!)])
      (cond
        [(equal? steps '((idle))) (void)]
        [(> k 3000) (raise '(broken never-rests))]
        [(pair? steps) (act! (pick steps)) (loop (+ k 1))]
        [(and (pair? (state-requests state)) (not (state-stopped? state)))
         (add! "answer" `(("request" . ,(asked-id (car (state-requests state)))) ("value" . "allow")))
         (loop (+ k 1))]
        [(and (held-by-a-question?) (not (state-stopped? state)))
         (add! "answer" `(("request" . ,(saved-id (find (lambda (r) (get r "holds")) (unanswered-questions)))) ("value" . "deny")))
         (loop (+ k 1))]
        [else (add! "continue" `(("turn" . ,(state-turn state)))) (loop (+ k 1))]))))

(define (facts s)
  (list (state-cost s) (state-allowed s) (state-parent s) (state-deadline s) (map work-child (state-works s)) (state-borrowed? s) (map work-name (state-works s)) (map news-id (untold s)) (waking-news? s) (state-chosen-facts s)
    (map (lambda (w) (and (work-begun w) (list (begun-end (work-begun w)) (call-state-status (begun-call (work-begun w))) (call-state-data (begun-call (work-begun w)))))) (state-works s))
    (map asked-id (state-questions s))
    (map car (next-step s)) (state-n s) (state-end s) (state-turn s) (state-settings s) (state-labels s)
    (state-offered s) (state-spent s) (state-data s) (state-tools s) (state-changes s) (state-cut s)
    (state-usage s) (state-effort s) (state-owed-here? s) (state-held s) (state-halted s) (map item-id (state-items s))))

(define (state-chosen-facts s) (list (state-agent-mark s) (turn-settings s) (state-stale s) (state-work-number s)))

(define checks 0)
(define seen (make-eq-hashtable))

(define (one-sequence!)
  (forget!)
  (add! "created" '(("folder" . "/")))
  (do ([k 0 (+ k 1)]) ((= k 60))
    (let ([steps (check!)])
      (for-each (lambda (s) (hashtable-update! seen (car s) add1 0)) steps)
      (cond
        [(chance (cond [(not (on-path "context-opened")) 60] [(equal? steps '((idle))) 3] [else 25])) (move!)]
        [(chance 40) (fork!)]
        [(and (pair? (running)) (chance 8)) (if (chance 2) (ask-parent!) (end-work!))]
        [(or (chance 3) (null? steps)) (disturb!)]
        [else (act! (pick steps))])
      (set! checks (+ checks 1))))
  (settle!)
  (must 'read-back (equal? (facts (read-back)) (facts state))))

(define (shown-records)
  (map (lambda (r) (list (saved-n r) (saved-id r) (saved-parent r) (type r) (without-fields (saved-body r) '("reply" "parts"))))
       (reverse records)))

(test "random sequences"
  (random-seed seed)
  (let loop ([i 0])
    (when (< i rounds)
      (let ([broken
             (guard (c [(and (pair? c) (eq? (car c) 'broken)) (cadr c)]
                       [(session-error? c) (condition-text c)])
               (one-sequence!)
               #f)])
        (cond
          [broken
           (for-each (lambda (r) (printf "~s\n" r)) (shown-records))
           (printf "steps ~s\n" (map car (next-step state)))
           (error 'next-step (format "sequence ~a from seed ~a breaks ~a" i seed broken))]
          [else (loop (+ i 1))]))))
  (for-each (lambda (step) (check (hashtable-ref seen step #f)))
    '(idle open-context ask summarize summarize-branch cut-vendor-data check start settle cancel finish
      end-turn))
  (for-each (lambda (type) (check (>= (hashtable-ref added type 0) (div rounds 20))))
    '("work-ended" "work-asked" "work-told" "hidden" "work-begun" "work-started" "from-later" "answer" "context-opened"))
  (check (> moves (div rounds 2)))
  (check (> forks (div rounds 5)))
  (when (getenv "ROUNDS")
    (let-values ([(types counts) (hashtable-entries added)]) (printf "~s\n" (vector-map cons types counts)))
    (printf "~a sequences, ~a checks, ~a moves, ~a refused, ~a forks\n" rounds checks moves refused forks)))
