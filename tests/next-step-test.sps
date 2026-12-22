;;; What comes next, for random sequences of records, against a model that
;;; looks only at the list of records and knows nothing of the state.
;;; ROUNDS sequences are tried, beginning with the random seed SEED.
(import (chezscheme) (json) (ai) (only (ai format) make-reply-builder reply-origin-for begin-text!
    append-part! begin-tool-call! set-stop! set-usage! finish-reply! make-usage)
  (test) (chai engine json) (chai engine errors) (chai engine state))

(define (variable name default) (let ([v (getenv name)]) (if v (string->number v) default)))
(define rounds (variable "ROUNDS" 1500))
(define seed (variable "SEED" 1))

(define (chance n) (= 0 (random n)))
(define (pick l) (list-ref l (random (length l))))
(define-syntax must
  (syntax-rules () [(_ rule e) (unless e (raise (list 'broken rule)))]))

;;; ---------------------------------------------------------------- the list

(define-record-type saved (fields n type body id parent))

(define records '())   ; latest first
(define state empty-state)
(define serial 0)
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
(define (end) (let ([r (find (lambda (r) (in-tree? (type r))) records)]) (and r (saved-id r))))
(define (path) (path-from (end)))
(define (on-path . types) (find (apply typed? types) (path)))

(define (entry r) (make-entry (saved-n r) (saved-id r) (saved-parent r) (saved-type r) (saved-body r)))
(define (branch-at id)
  (branch-state (map entry (reverse (path-from id))) (lambda (id) (get (the id) "parts"))))

(define (add-at! type body parent)
  (let* ([body (string->json (json->string body))]
         [r (make-saved (+ 1 (length records)) type body (format "r~a" (+ serial 1)) parent)])
    (set! state (advance state (entry r) branch-at))
    (set! serial (+ serial 1))
    (set! records (cons r records))
    (hashtable-set! by-id (saved-id r) r)
    (saved-id r)))
(define (add! type body) (add-at! type body (and (in-tree? type) (end))))
(define (try-at! type body parent)
  (guard (c [(session-error? c) #f]) (add-at! type body parent)))
(define (try! type body) (guard (c [(session-error? c) #f]) (add! type body)))

;;; ---------------------------------------------------------------- the model

(define (waiting)   ; oldest first
  (define gone
    (apply append
      (map (lambda (r) (items (or (get r "takes") (get r "messages"))))
           (all "model-started" "taken-back" "cancel"))))
  (remp (lambda (r) (member (saved-id r) gone)) (reverse (all "user-message"))))

(define ends-turn? (typed? "turn-ended" "moved" "forked"))
(define (this-turn)
  (let loop ([rest records])
    (if (or (null? rest) (ends-turn? (car rest))) '() (cons (car rest) (loop (cdr rest))))))
(define (in-turn type) (filter (typed? type) (this-turn)))
(define (cancelled?) (pair? (in-turn "cancel")))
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
(define (unanswered) (remp result-of (calls-of (latest "message"))))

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
           (or (not message) (pair? (calls-of message)))))))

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
           (and (ended-badly? (car rest)) (pair? (as-of rest (waiting)))
                (if (and (as-of (cdr rest) (moving?)) (not (eq? (earlier) 'a-turn))) 'a-move 'a-turn))]
          ;; Another move takes the place of one that failed.
          [("moved" "summary-asked") (and (pair? (as-of rest (waiting))) (eq? (earlier) 'a-turn) 'a-turn)]
          [("forked" "continue") #f]
          [("taken-back") (and (pair? (as-of rest (waiting))) (earlier))]
          [else (earlier)]))))
(define (held-by-a-move?) (eq? (held-by-an-end) 'a-move))

(define (held-by-the-end-of-an-engine?)
  (let loop ([rest (reverse records)] [crashes 0] [held? #f])
    (if (null? rest)
        held?
        (case (type (car rest))
          [("resumed")
           (let ([crashes (if (equal? (get (car rest) "after") "crash") (+ crashes 1) crashes)])
             (loop (cdr rest) crashes
               (or held? (equal? (get (car rest) "after") "reboot") (>= crashes 2))))]
          [("message" "tool-result") (loop (cdr rest) 0 held?)]
          [("turn-ended" "moved" "forked") (loop (cdr rest) 0 #f)]
          [("continue") (loop (cdr rest) 0 #f)]
          [else (loop (cdr rest) crashes held?)]))))
(define (held?) (or (held-by-an-end) (held-by-the-end-of-an-engine?)))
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

;; What the model is sent at a record: (KIND ID) of each piece, oldest first.
(define (sent id)
  (let loop ([rest (reverse (path-from id))] [found '()])
    (if (null? rest)
        (reverse found)
        (let ([r (car rest)])
          (define (with . kinds)
            (loop (cdr rest) (append (map (lambda (k) (list k (saved-id r))) kinds) found)))
          (case (type r)
            [("context-opened")
             (let ([left (remp (lambda (x) (eq? (car x) 'effort)) (reverse found))] [kept (get r "kept")])
               (loop (cdr rest)
                 (reverse (if kept (memp (lambda (x) (equal? (cadr x) kept)) left) left))))]
            [("model-started") (apply with (map (lambda (m) 'user) (items (get r "takes"))))]
            [("message") (with 'reply)]
            [("message-abandoned")
             (if (stopped-reply? r) (with 'reply) (with))]
            [("tool-result") (with 'result)]
            [("instruction") (with 'instruction)]
            [("effort-changed") (with 'effort)]
            [("moved" "forked")
             (cond [(not (get r "told")) (with)] [(get r "summary") (with 'left)] [else (with 'told)])]
            [else (with)])))))

(define (rests? id)
  (let ([path (path-from id)])
    (for-all
      (lambda (call)
        (exists (lambda (r) (and (string=? (type r) "tool-result") (equal? (get r "call") call))) path))
      (apply append (map calls-of (filter (typed? "message") path))))))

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

;;; ---------------------------------------------------------------- the rules

(define (check-state!)
  (must 'held (eq? (and (held?) #t) (and (or (state-held state) (state-halted state)) #t)))
  (must 'stopped (eq? (and (stopped?) #t) (and (state-stopped? state) #t)))
  (must 'waiting (equal? (map pending-id (state-pending state)) (map saved-id (waiting))))
  (must 'the-model-is-sent-the-branch-and-no-more
    (equal? (sent (end))
      (map (lambda (i) (list (item-kind i) (item-id i)))
           (remp (lambda (i) (eq? (item-kind i) 'tools)) (reverse (state-items state))))))
  (must 'context
    (equal? (let ([c (on-path "context-opened")]) (and c (saved-id c)))
      (and (state-context state) (context-id (state-context state)))))
  (must 'plugin-data
    (equal? (let ([d (on-path "plugin-data")]) (and d (get d "value")))
      (let ([d (assoc "p" (state-data state))]) (and d (cdr d)))))
  (must 'usage
    (equal? (let ([m (on-path "message")]) (and m (get m "reply" "usage" "output")))
      (json-ref (state-usage state) "output")))
  (must 'name
    (equal? (let ([s (find (lambda (r) (get r "name")) (all "settings"))]) (and s (get s "name")))
      (state-setting state "name")))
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
        (and (equal? (get r "call") id) (equal? (get r "kind") "approval")
             (not (exists (lambda (a) (equal? (get a "request") (saved-id r))) (all "answer")))))
      (all "request")))
  (must 'calls-first (for-all (lambda (n) (memq n '(check start settle cancel finish))) names))
  (must 'only-the-unanswered (for-all (lambda (s) (member (id-of s) (unanswered))) steps))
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
      (for-all (lambda (id) (or (exists (lambda (s) (equal? (id-of s) id)) steps) (approval-open? id)))
        (unanswered)))))

(define (check-step! s)
  (define (steers list) (filter (lambda (r) (equal? (get r "mode") "steer")) list))
  (define limit (let ([s (find (lambda (r) (get r "step-limit")) (all "settings"))]) (and s (get s "step-limit"))))
  (case (car s)
    [(ask)
     (must 'context-first (on-path "context-opened"))
     (must 'takes
       (equal? (cadr s)
         (map saved-id
           (cond
             [(open?) (steers (waiting))]
             [else (cons (car (waiting)) (steers (cdr (waiting))))]))))
     (must 'something-to-answer (or (pair? (cadr s)) (and (owed?) (reply-turn?))))
     (must 'within-the-limit (or (not limit) (< (steps-taken) limit)))]
    [(summarize-branch) (must 'moves-only-when-asked (and (moving?) (not (cancelled?))))]
    [(idle) (must 'idle-with-nothing-left (and (null? (waiting)) (not (open?))))]
    [(end-turn)
     (must 'cancelled-when-cancelled (eq? (equal? (cadr s) "cancelled") (cancelled?)))
     (when (member (cadr s) '("done" "cut"))
       (must 'done-means-answered (not (and (reply-turn?) (owed?))))
       (must 'no-steer-is-left (null? (steers (waiting)))))
     (when (equal? (cadr s) "step-limit") (must 'the-limit (>= (steps-taken) limit)))]
    [else (void)]))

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
      (or (stopped?) (state-unknown? state) (pair? (state-requests state)))))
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
    (message->json (finish-reply! b))))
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
    [(0 1) (add! "user-message" `(("parts" . ,parts) ("mode" . ,(pick '("steer" "follow-up")))))]
    [(2)
     (when (pair? (state-pending state))
       (try! "taken-back" `(("messages" . ,(vector (pending-id (pick (state-pending state))))))))]
    [(3)
     (when (chance 2)
       (try! "cancel"
         `(("turn" . ,(+ (state-turn state) (pick '(0 0 -1 1))))
           ("messages" . ,(list->vector (map pending-id (state-pending state)))))))]
    [(4)
     (let ([requests (state-requests state)])
       (try! "answer"
         `(("request" . ,(if (pair? requests) (asked-id (pick requests)) "r3"))
           ("value" . ,(pick '("allow" "deny"))))))]
    [(5) (try! "continue" `(("turn" . ,(+ (state-turn state) (pick '(0 0 0 -1))))))]
    [(6)
     (case (random 4)
       [(0)
        (add! "tools-offered"
          `(("client" . "c")
            ("tools" . ,(pick '(#() #((("name" . "x") ("description" . "d") ("client" . "c"))))))))]
       [(1) (add! "settings" (pick `((("name" . ,(format "n~a" serial))) (("step-limit" . ,(+ 1 (random 3)))))))]
       [(2) (add! "label" `(("on" . ,(saved-id (pick records))) ,@(pick '(() (("text" . "l"))))))]
       [else (when (end) (add! "plugin-data" `(("name" . "p") ("value" . ,serial))))])]
    [(7) (when (chance 3) (try! "context-asked" `(("how" . ,(pick '("summary" "reload"))))))]
    [(8) (when (chance 2) (add! "resumed" `(("after" . ,(pick '("crash" "crash" "stop" "reboot"))))))]
    [else (void)]))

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
  (let* ([to (saved-id (pick (filter (lambda (r) (in-tree? (type r))) records)))]
         [able? (and (rests? to) (not (open?)))] [old (sent to)] [queue (map saved-id (waiting))])
    (if (and able? (chance 3))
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
  (let* ([at (saved-id (pick (filter (lambda (r) (in-tree? (type r))) records)))] [branch (path-from at)]
         [old (sent at)])
    (when (rests? at)
      (let* ([taken (apply append (map (lambda (r) (items (get r "takes"))) branch))]
             [ids (append taken (map saved-id branch))]
             [copied
              (filter
                (lambda (r)
                  (or (member (saved-id r) ids) (member (type r) '("created" "settings" "tools-offered"))
                      (and (string=? (type r) "label") (member (get r "on") ids))))
                (reverse records))]
             [numbered
              (map (lambda (r n) (make-saved n (type r) (saved-body r) (saved-id r) (saved-parent r))) copied
                (map add1 (iota (length copied))))])
        (set! forks (+ forks 1))
        (set! serial (+ serial 1))
        (set! records
          (cons
            (make-saved (+ 1 (length numbered)) "forked" '(("from" . "s")) (format "r~a" serial) at)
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
      ,@(if (chance 6)
            '(("spent" . #((("provider" . "p") ("model" . "m") ("uncached" . 1) ("output" . 3)))))
            '()))))
(define (outcome) (pick '("done" "done" "done" "failed" "unknown" "not-run")))

(define (ask! purpose takes)
  (define reply? (string=? purpose "reply"))
  (define point (compaction-point state))
  (when (and reply? (chance 4)) (add! "instruction" '(("text" . "told"))))
  (when (and reply? (chance 6)) (add! "effort-changed" '(("effort" . "high"))))
  (when (and reply? (chance 6))
    (add! "tools-changed" '(("added" . #((("name" . "x") ("description" . "d")))) ("removed" . #()))))
  (let ([asked (add! "model-started" `(("purpose" . ,purpose) ("takes" . ,(list->vector takes))))])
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
            `(("why" . "compaction") ("system" . #()) ("tools" . #()) ("summary" . "s")
              ("usage" . (("output" . 7))) ("kept" . ,(item-id point))))]
         [else
          (let ([to (json-ref (state-moving state) "to")])
            (if (state-cancelled? state)
                (must 'no-move-after-a-cancel (not (try-at! "moved" (moved-body "s") to)))
                (add-at! "moved" (moved-body "s") to)))])])))

(define (act! step)
  (define (call) (call-state-id (cadr step)))
  (define (start!) (add! "tool-started" `(("call" . ,(call)) ("data" . ()) ("locks" . #()))))
  (define (request! kind) (add! "request" `(("call" . ,(call)) ("kind" . ,kind) ("question" . "?"))))
  (case (car step)
    [(idle) (void)]
    [(open-context) (add! "context-opened" '(("why" . "start") ("system" . #()) ("tools" . #())))]
    [(ask) (ask! "reply" (cadr step))]
    [(summarize) (ask! "summary" '())]
    [(summarize-branch) (ask! "branch-summary" '())]
    [(cut-vendor-data) (add! "vendor-data-cut" '())]
    [(check)
     (case (random 5)
       [(0) (request! "approval")]
       [(1) (result! (call) (outcome))]
       [(2) (request! "question")]
       [else (start!)])]
    [(start) (start!)]
    [(settle) (when (chance 2) (result! (call) (outcome)))]
    [(cancel) (when (chance 2) (result! (call) (pick '("cancelled" "done"))))]
    [(finish) (result! (call) (caddr step))]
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
        [else (add! "continue" `(("turn" . ,(state-turn state)))) (loop (+ k 1))]))))

(define (facts s)
  (list (map car (next-step s)) (state-n s) (state-end s) (state-turn s) (state-settings s) (state-labels s)
    (state-offered s) (state-spent s) (state-data s) (state-tools s) (state-changes s) (state-cut s)
    (state-usage s) (state-effort s) (state-owed-here? s) (state-held s) (state-halted s) (map item-id (state-items s))))

(define checks 0)
(define seen (make-eq-hashtable))

(define (one-sequence!)
  (forget!)
  (add! "created" '(("folder" . "/")))
  (do ([k 0 (+ k 1)]) ((= k 60))
    (let ([steps (check!)])
      (for-each (lambda (s) (hashtable-update! seen (car s) add1 0)) steps)
      (cond
        [(and (chance (if (equal? steps '((idle))) 3 25)) (end)) (move!)]
        [(and (chance 40) (end)) (fork!)]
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
  (check (> moves (div rounds 2)))
  (check (> forks (div rounds 5)))
  (when (getenv "ROUNDS")
    (printf "~a sequences, ~a checks, ~a moves, ~a refused, ~a forks\n" rounds checks moves refused forks)))
