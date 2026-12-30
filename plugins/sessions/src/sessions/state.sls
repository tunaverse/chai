(library (sessions state)
  (export
    empty-state advance next-step at-rest? expected? asks-only? ending-records
    state-n state-about state-inbox state-turn state-asked state-background state-stopping? state-waits? state-failure
    state-long? state-spent state-cost state-model state-effort state-labels state-questions state-kept state-moving
    state-held? state-told to-take left-items
    items end-of tokens wanted
    place-of move-text fork-records tree
    call-id call-name call-arguments call-started? call-ended? find-call open-calls
    message-n message-key message-body
    question-n question-key question-call question-text question-choices question-answer
    ref)
  (import (chezscheme) (json))

  (define ref
    (case-lambda
      [(object name) (ref object name #f)]
      [(object name default) (let ([found (assoc name object)]) (if found (cdr found) default))]))

  ;; (WITH-state s [field value] ...) is a copy with other values, so that a
  ;; reader on another thread always has a whole state.
  (define-syntax define-state
    (lambda (x)
      (define (name k . parts)
        (datum->syntax k
          (string->symbol
            (apply string-append (map (lambda (p) (if (string? p) p (symbol->string (syntax->datum p)))) parts)))))
      (syntax-case x ()
        [(k state make with field ...)
         (with-syntax ([(get ...) (map (lambda (f) (name #'k #'state "-" f)) #'(field ...))])
           #'(begin
               (define-record-type (state make state?) (nongenerative) (sealed #t) (fields field ...))
               (define-syntax with
                 (lambda (y)
                   (syntax-case y ()
                     [(_ s [changed value] (... ...))
                      (with-syntax ([(argument (... ...))
                                     (map (lambda (f getter)
                                            (or (exists (lambda (c v) (and (eq? (syntax->datum c) f) v))
                                                  #'(changed (... ...)) #'(value (... ...)))
                                                #`(#,getter it)))
                                          '(field ...) (list #'get ...))])
                        #'(let ([it s]) (make argument (... ...))))])))))])))

  ;; What going back changes, and nothing else does it change.
  (define-state branch make-branch branch-with
    n            ; of the record it ends at
    history      ; ((number of the record it came with . what the model is shown) ...), latest first
    tokens       ; that the vendor counted up to the last reply, or #f
    begun        ; the ids of the calls that ended on it
    taken)       ; the numbers of the news it was shown

  (define-state state make-state state-with
    n about
    branch
    places       ; ((n . branch) ...), latest first: from where one can go on
    befores      ; ((number of a message . the place before it) ...), of each that the model was shown
    labels       ; ((n . text) ...)
    news         ; messages that tell of a call, as in the inbox, whether taken or not
    inbox        ; messages, oldest first, that no request has shown the model
    turn         ; the number of the request that began it, or #f between two turns
    asked        ; the number of a request to the model that has no reply yet, or #f
    failure      ; why the last one failed
    cuts         ; starts of the program since anything was achieved
    calls        ; of the last reply
    background   ; calls that go on though their result was given
    questions    ; that calls which go on asked the user
    wanted       ; room, that the user asked for: his words, or #f
    long?        ; the request that failed was too long for the model
    made-room?   ; in this turn, or could not be
    cut?         ; the last reply was cut off at its longest
    stopping?
    held?        ; after a stop or a move only the user or the parent begins a turn
    waits?       ; its last turn ended while its agents or commands worked
    spent        ; tokens, on all branches
    cost         ; in dollars, on all branches, of the replies whose price is known
    model        ; that the user chose for the session, or #f
    effort       ; likewise
    kept         ; numbers of messages in the inbox that wait until the user sends them on or takes them back
    moving       ; a move that waits for its summary, as (n to from instructions), or #f
    told)        ; what the model was last told beside the conversation: the body of that record, or #f

  (define empty-state
    (make-state 0 '() (make-branch 0 '() #f '() '()) '() '() '() '() '() #f #f #f 0 '() '() '() #f #f #f #f #f #f #f 0 0 #f #f
      '() #f #f))

  (define-record-type message (nongenerative) (sealed #t) (fields n key body))
  (define-record-type question (nongenerative) (sealed #t) (fields n key call text choices answer))
  (define-record-type call (nongenerative) (sealed #t) (fields id name arguments started? result images))
  (define (call-ended? c) (and (call-result c) #t))
  (define (open-calls s) (remp call-ended? (state-calls s)))
  (define (call-named id calls) (find (lambda (c) (string=? (call-id c) id)) calls))
  (define (find-call s id) (or (call-named id (state-calls s)) (call-named id (state-background s))))

  (define (items s) (reverse (branch-history (state-branch s))))
  (define (end-of s) (branch-n (state-branch s)))
  (define (tokens s) (branch-tokens (state-branch s)))
  (define (wanted s) (state-wanted s))

  (define (from-item items n) (if (or (null? items) (= (caar items) n)) items (from-item (cdr items) n)))

  (define (user-item text) `(("role" . "user") ("text" . ,text)))
  (define (picture-item text images) (if images `(,@(user-item text) ("images" . ,images)) (user-item text)))
  (define (program-item text) (user-item (string-append "[From Chai]\n" text)))
  (define (result-item c)
    `(("role" . "result") ("call" . ,(call-id c)) ("name" . ,(call-name c)) ("text" . ,(call-result c))
      ,@(if (call-images c) `(("images" . ,(call-images c))) '())))
  (define (message-item m begun)
    (let* ([body (message-body m)] [from (ref body "from")] [call (ref body "call")])
      (picture-item
        (if (string=? from "user")
            (or (ref body "expanded") (ref body "text"))
            (format "[From ~a~a]\n~a" from
              (if (and call (not (member call begun)))
                  ", begun in a part of this conversation that the user went back from"
                  "")
              (ref body "text")))
        (ref body "images"))))
  ;; MESSAGE is the reply as its vendor gave it, which alone has what goes back to the vendor unchanged.
  (define (reply-item text calls message)
    `(("role" . "assistant") ("text" . ,text)
      ("calls" . ,(list->vector
                     (map (lambda (c)
                            `(("id" . ,(call-id c)) ("name" . ,(call-name c)) ("arguments" . ,(call-arguments c))))
                      calls)))
      ("message" . ,message)))

  (define (reply-text parts)
    (apply string-append
      (map (lambda (p) (if (equal? (ref p "type") "text") (ref p "text" "") "")) (vector->list parts))))

  ;; (name . arguments) of each call, of a reply that stopped to have them run: one that was cut or refused may hold calls
  ;; that the model did not finish or mean.
  (define (reply-calls body)
    (define (arguments text)
      (guard (c [(json-error? c) `(("invalid_json" . ,text))])
        (if (string=? text "") '() (string->json text))))
    (if (equal? (ref body "stop") "tool-calls")
        (map (lambda (p) (cons (ref p "name") (arguments (ref p "arguments" ""))))
          (filter (lambda (p) (equal? (ref p "type") "tool-call")) (vector->list (ref body "parts"))))
        '()))

  (define (misfit what . irritants) (apply errorf #f (string-append what "~{ ~s~}") (list irritants)))

  (define (change-call s id change)
    (define c (or (call-named id (open-calls s)) (misfit "no such call goes on:" id)))
    (map (lambda (x) (if (eq? x c) (change c) x)) (state-calls s)))

  (define (without-questions s call) (remp (lambda (q) (equal? (question-call q) call)) (state-questions s)))

  ;; The state on the branch as it is after record N, with what more the model
  ;; is shown, latest first. Between a call and its result there is no place.
  (define-syntax grown
    (syntax-rules ()
      [(_ s n items change ...)
       (let* ([after s]
              [b (branch-with (state-branch after) [n n]
                   [history (append (map (lambda (item) (cons n item)) items) (branch-history (state-branch after)))]
                   change ...)])
         (state-with after [branch b]
           [places (if (null? (open-calls after)) (cons (cons n b) (state-places after)) (state-places after))]))]))

  ;; What waits once the conversation is at B. News is told on each branch
  ;; that began what it tells of, and else once.
  (define (waiting s b)
    (define (waits? m)
      (if (member (ref (message-body m) "call") (branch-begun b))
          (not (memv (message-n m) (branch-taken b)))
          (not (assv (message-n m) (state-befores s)))))
    (list-sort (lambda (a b) (< (message-n a) (message-n b)))
      (append (remp (lambda (m) (ref (message-body m) "call")) (state-inbox s)) (filter waits? (state-news s)))))

  (define (asker? m) (member (ref (message-body m) "from") '("user" "the parent")))
  (define (with-askers kept inbox)
    (append kept (filter (lambda (n) (not (memv n kept))) (map message-n (filter asker? inbox)))))

  ;; The messages that the next request is to take: what was sent for the turn that goes on, and between two turns also
  ;; the first of those sent for after it, which begins one alone.
  (define (to-take s)
    (let* ([waiting (remp (lambda (m) (memv (message-n m) (state-kept s))) (state-inbox s))]
           [now (remp (lambda (m) (ref (message-body m) "after")) waiting)])
      (cond
        [(or (state-turn s) (pair? now)) now]
        [(pair? waiting) (list (car waiting))]
        [else '()])))

  (define (closed s)
    (state-with s [turn #f] [asked #f] [failure #f] [cuts 0] [calls '()] [stopping? #f] [long? #f] [made-room? #f]
      [cut? #f]))

  (define (left-item summary)
    (cons '("summary" . #t)
      (user-item (format "The following is a summary of a branch that this conversation came back from:\n\n<summary>\n~a\n</summary>"
                   summary))))

  (define (paid s spent cost) (state-with s [spent (+ (state-spent s) spent)] [cost (+ (state-cost s) cost)]))

  ;; "" takes a choice back.
  (define (chosen given before) (cond [(not given) before] [(string=? given "") #f] [else given]))

  ;; A record that cannot follow the others raises, and is not saved.
  (define (advance before n type key body)
    (define s (state-with before [n n]))
    (define (get name) (ref body name))
    (define (settled!) (when (pair? (open-calls s)) (misfit "calls are open")))
    (unless (eq? (= n 1) (string=? type "created"))
      (misfit (if (= n 1) "there is no such session" "there is a session of that name already")))
    (unless (> n (state-n before)) (misfit "it is there already:" n))
    (case type
      [("created") (grown (state-with s [about body] [model (get "model")] [effort (get "effort")]) n '())]
      [("message")
       (let ([asks? (member (get "from") '("user" "the parent"))] [m (make-message n key body)])
         (state-with s
           [inbox (append (state-inbox s) (list m))]
           [news (if (get "call") (cons m (state-news s)) (state-news s))]
           [held? (and (state-held? s) (not asks?))]
           [background (remp (lambda (c) (equal? (call-id c) (get "call"))) (state-background s))]
           [questions (without-questions s (get "call"))]
           [cuts (if asks? 0 (state-cuts s))]))]
      [("taken-back")
       (unless (exists (lambda (m) (and (eqv? (message-n m) (get "message")) (asker? m))) (state-inbox s))
         (misfit "this waits no more:" (get "message")))
       (state-with s [inbox (remp (lambda (m) (eqv? (message-n m) (get "message"))) (state-inbox s))]
         [kept (remv (get "message") (state-kept s))])]
      [("sent-on")
       (let ([sent (vector->list (get "messages"))])
         (state-with s [kept (remp (lambda (n) (memv n sent)) (state-kept s))] [held? #f] [cuts 0]))]
      [("move-asked")
       (unless (and (not (state-turn s)) (null? (open-calls s)) (not (state-moving s)))
         (misfit "the session is at work"))
       (state-with s [moving (list n (get "to") (get "from") (get "instructions"))])]
      ;; The session stays where it was. What was sent meanwhile was meant for the other place, and waits, but for what
      ;; came after a stop. News from what it began is kept back by neither. A stop of one that waits for such news ends
      ;; the wait, as between two turns, so the stop stands.
      [("move-failed")
       (unless (state-moving s) (misfit "nothing is being moved"))
       (let ([stopped? (state-stopping? s)])
         (state-with s [moving #f] [stopping? (and stopped? (state-waits? s))]
           [kept (if stopped? (state-kept s) (with-askers (state-kept s) (state-inbox s)))]))]
      [("asked")
       (settled!)
       (let*-values ([(b) (state-branch s)] [(takes) (vector->list (get "takes"))]
                     [(taken left) (partition (lambda (m) (memv (message-n m) takes)) (state-inbox s))])
         (unless (= (length taken) (length takes)) (misfit "taken already:" takes))
         (grown
           (state-with s [turn (or (state-turn s) n)] [asked n] [calls '()] [failure #f] [long? #f] [cut? #f]
             [inbox left]
             [befores (append (map (lambda (n) (cons n (branch-n b))) takes) (state-befores s))])
           n (reverse (map (lambda (m) (message-item m (branch-begun b))) taken))
           [taken (append takes (branch-taken b))]))]
      [("reply")
       (unless (eqv? (state-asked s) (get "asked")) (misfit "this answers no open request"))
       (let ([calls (let loop ([cs (reply-calls body)] [i 1])
                      (if (null? cs)
                          '()
                          (cons (make-call (format "~a.~a" n i) (caar cs) (cdar cs) #f #f #f)
                                (loop (cdr cs) (+ i 1)))))])
         (grown (paid (state-with s [asked #f] [cuts 0] [calls calls] [cut? (equal? (get "stop") "length")])
                  (or (get "tokens") 0) (or (get "cost") 0))
           n (list (reply-item (reply-text (get "parts")) calls
                     (cons '("role" . "assistant")
                       (remp (lambda (f) (member (car f) '("asked" "tokens" "price"))) body))))
           [tokens (get "tokens")]))]
      [("failed")
       (grown (paid (state-with s [failure (get "why")] [long? (get "too-long")]) (or (get "tokens") 0) (or (get "cost") 0))
         n '())]
      [("started")
       (let ([started (lambda (c) (make-call (call-id c) (call-name c) (call-arguments c) #t #f #f))])
         (grown (state-with s [calls (change-call s (get "call") started)]) n '()))]
      [("ended")
       (let* ([id (get "call")] [background? (string=? (get "outcome") "background")]
              [calls (change-call s id (lambda (c)
                                         (make-call id (call-name c) (call-arguments c) (call-started? c)
                                           (get "text") (get "images"))))])
         (grown
           (state-with s [calls calls] [cuts 0]
             ;; One in the background goes through all advice again after a
             ;; restart, which then needs the answers it had.
             [questions (if background? (state-questions s) (without-questions s id))]
             [background
              (if background? (append (state-background s) (list (call-named id calls))) (state-background s))])
           ;; A model wants the results in the order of the calls.
           n (if (for-all call-ended? calls) (reverse (map result-item calls)) '())
           [begun (cons id (branch-begun (state-branch s)))]))]
      ;; Also between two turns: it may wait for its agents, and whoever waits
      ;; for it has to be told that it does no more.
      [("stop") (state-with s [stopping? #t] [held? #t] [kept (with-askers (state-kept s) (state-inbox s))])]
      [("turn-ended")
       (settled!)
       ;; A stop holds it itself, and what the user said after the stop has released it again.
       (let ([held? (or (state-held? s) (not (member (get "why") '("done" "stopped"))))])
         (grown (state-with (closed s) [wanted #f] [waits? (get "waits")] [held? held?]) n '()))]
      [("restarted") (state-with s [cuts (+ 1 (state-cuts s))])]
      [("question")
       (unless (call-named (get "call") (append (open-calls s) (state-background s)))
         (misfit "no such call goes on:" (get "call")))
       (state-with s
         [questions (append (state-questions s)
                      (list (make-question n key (get "call") (get "text") (get "choices") #f)))])]
      [("answer")
       (let ([q (find (lambda (q) (eqv? (question-n q) (get "question"))) (state-questions s))])
         (unless (and q (not (question-answer q))) (misfit "this waits for no answer:" (get "question")))
         (state-with s [cuts 0]
           [questions (map (lambda (x)
                             (if (eq? x q)
                                 (make-question (question-n q) (question-key q) (question-call q) (question-text q)
                                   (question-choices q) (get "text"))
                                 x))
                           (state-questions s))]))]
      [("tried") (paid s (or (get "tokens") 0) (or (get "cost") 0))]
      [("told") (state-with s [told body])]
      ;; It has its place in the conversation, and nothing else follows from it.
      [("note") (grown s n '())]
      [("label")
       (state-with s [labels (append (if (get "text") (list (cons (get "on") (get "text"))) '())
                               (remp (lambda (l) (eqv? (car l) (get "on"))) (state-labels s)))])]
      [("room-wanted")
       (state-with s [wanted (get "words")] [made-room? (or (state-made-room? s) (and (state-long? s) (not (get "words"))))])]
      [("setting")
       (let ([title (get "title")])
         (state-with s [model (chosen (get "model") (state-model s))] [effort (chosen (get "effort") (state-effort s))]
           [about (if title
                      (cons (cons "title" title) (remp (lambda (f) (string=? (car f) "title")) (state-about s)))
                      (state-about s))]))]
      [("summary")
       (settled!)
       (let* ([from (get "from")] [kept (if from (from-item (items s) from) '())])
         ;; A result without its call is refused by vendors.
         (when (and from (or (null? kept) (string=? (ref (cdar kept) "role") "result")))
           (misfit "nothing can be kept from there on:" from))
         (grown (state-with (paid s (get "tokens") (or (get "cost") 0)) [wanted #f] [made-room? (or (state-made-room? s) (state-long? s))]
                  [failure #f] [long? #f]
                  [branch (branch-with (state-branch s) [tokens #f]
                            [history (append (reverse kept)
                                       (list (cons* n '("summary" . #t)
                                                    (user-item (string-append "[Summary of the conversation so far]\n"
                                                                 (get "text"))))))])])
           n '()))]
      [("moved")
       (settled!)
       (let* ([b (cdr (or (assv (get "to") (state-places s)) (misfit "no place to go on from:" (get "to"))))]
              [inbox (waiting s b)]
              ;; What was sent while the summary was made is for here, and begins a turn.
              [sent-for-here?
               (and (state-moving s)
                    (exists (lambda (m)
                              (and (asker? m) (> (message-n m) (car (state-moving s)))
                                   (not (memv (message-n m) (state-kept s)))))
                      inbox))]
              [summary (get "summary")])
         (grown
           (state-with (paid (closed s) (or (get "tokens") 0) (or (get "cost") 0)) [branch b] [moving #f]
             [held? (not sent-for-here?)] [waits? #f] [inbox inbox])
           n (append (if (get "told") (list (program-item (get "told"))) '())
               (if summary (list (left-item summary)) '()))))]
      ;; What goes on in the session it was copied from is nothing to this one.
      [("forked")
       (settled!)
       (grown (state-with (closed s) [background '()] [questions '()] [wanted #f] [held? #t] [waits? #f] [spent 0] [cost 0])
         n (if (get "told") (list (program-item (get "told"))) '()))]
      [else (misfit "unknown record:" type)]))

  (define most-cuts 5)

  ;; What the session does next, whether it has just been read from the disk
  ;; or has been at work for hours:
  ;;   (rest)   (ask)   (run call ...)   (stop call ...)   (make-room)   (end WHY)
  ;; After many ends in a row nothing is touched any more, as any of it may
  ;; be what ends the program.
  (define (next-step s)
    (define (unless-room-is-wanted step) (if (state-wanted s) '(make-room) step))
    (cond
      [(> (state-cuts s) most-cuts) '(end "Chai ended several times while this went on")]
      ;; Also when it is to stop: whoever summarises says then that the move did not happen.
      [(state-moving s) '(make-room)]
      [(state-stopping? s) (if (null? (open-calls s)) '(end "stopped") (cons 'stop (open-calls s)))]
      [(pair? (open-calls s)) (cons 'run (open-calls s))]
      ;; A request that failed has been tried as often as is worth it, but for one too long, which making room can mend.
      [(state-failure s) (if (and (state-long? s) (not (state-made-room? s))) '(make-room) (list 'end (state-failure s)))]
      [(state-cut? s) '(end "the model's reply was cut off at the most it can have")]
      [(and (state-turn s) (not (state-asked s)) (null? (state-calls s)) (null? (to-take s))) '(end "done")]
      [(or (state-turn s) (and (pair? (to-take s)) (not (state-held? s)))) (unless-room-is-wanted '(ask))]
      [else (unless-room-is-wanted '(rest))]))

  (define (at-rest? s) (and (eq? (car (next-step s)) 'rest) (null? (state-background s))))

  ;; Whether it will end another turn without anybody's asking.
  (define (expected? s)
    (or (state-turn s) (state-stopping? s)
        (and (not (state-held? s)) (or (pair? (to-take s)) (pair? (state-background s)) (state-waits? s)))))

  ;; Whether nothing goes on but the user's thinking.
  (define (asks-only? s)
    (and (pair? (open-calls s))
         (for-all (lambda (c)
                    (exists (lambda (q) (and (string=? (question-call q) (call-id c)) (not (question-answer q))))
                      (state-questions s)))
           (open-calls s))))

  (define (ending-records s why waits?)
    (append
      (map (lambda (c)
             (list "ended" #f
               `(("call" . ,(call-id c)) ("outcome" . ,(if (call-started? c) "unknown" "not run"))
                 ("text" . ,(if (call-started? c)
                                "This was cut off. It may have run, or run in part: check before running it again."
                                "This did not run.")))))
           (open-calls s))
      (list (list "turn-ended" #f `(("why" . ,why) ("waits" . ,waits?))))))

  ;;; The tree. It is nowhere saved as such: each of these records comes after
  ;;; the one before it, and moved after the one it names.

  (define tree-types
    '("created" "asked" "reply" "failed" "started" "ended" "turn-ended" "summary" "note" "moved" "forked"))

  ;; From where to go on when the user chose the record N: before what he
  ;; said, and after anything else with the results of its calls.
  (define (place-of s n)
    (cond
      [(assv n (state-befores s)) => cdr]
      [else
       (let ([after (filter (lambda (p) (>= (car p) n)) (state-places s))])
         (if (null? after) (misfit "no place to go on from:" n) (car (car (last-pair after)))))]))

  (define not-undone
    "Files, and whatever else was changed after this point, were not changed back. Read a file again before you rely \
     on it.")
  ;; What the model is told on going back to TO, or #f.
  (define (move-text s to)
    (define begun (branch-begun (cdr (assv to (state-places s)))))
    (define changed?
      (exists (lambda (p) (and (> (car p) to) (not (eq? (branch-begun (cdr p)) begun)))) (state-places s)))
    (and changed? (string-append "The user went back to this point. " not-undone)))

  ;; (n . the number of the one before it), latest first. RECORDS are vectors
  ;; as sessions:records gives them.
  (define (tree records)
    (let loop ([records records] [end #f] [found '()])
      (if (null? records)
          found
          (let* ([r (car records)] [n (vector-ref r 0)] [type (vector-ref r 1)])
            (if (member type tree-types)
                (loop (cdr records) n
                  (cons (cons n (if (string=? type "moved") (ref (vector-ref r 4) "to") end)) found))
                (loop (cdr records) end found))))))

  (define (path-to n parents)
    (define above (make-eqv-hashtable))
    (for-each (lambda (p) (hashtable-set! above (car p) (cdr p))) parents)
    (let up ([n n]) (if n (cons n (up (hashtable-ref above n #f))) '())))

  ;; Of what the model is shown, what a pending move leaves: items that are not on the way to where it goes. RECORDS are
  ;; all of the session.
  (define (left-items s records)
    (define path (make-eqv-hashtable))
    (for-each (lambda (n) (hashtable-set! path n #t)) (path-to (cadr (state-moving s)) (tree records)))
    (remp (lambda (item) (hashtable-ref path (car item) #f)) (items s)))

  ;; What a copy of the session has whose conversation is that up to TO. The
  ;; numbers stay, as records name each other by them.
  (define (fork-records s id records to)
    (define (number-set numbers)
      (let ([set (make-eqv-hashtable)])
        (for-each (lambda (n) (hashtable-set! set n #t)) numbers)
        set))
    (define path (number-set (path-to to (tree records))))
    (define b (cdr (assv to (state-places s))))
    (define taken (number-set (branch-taken b)))
    (define (of? r)
      (let ([n (vector-ref r 0)] [type (vector-ref r 1)] [body (vector-ref r 4)])
        (or (hashtable-ref path n #f)
            (and (string=? type "message")
                 (or (hashtable-ref taken n #f) (member (ref body "call") (branch-begun b))))
            (and (string=? type "label")
                 (or (hashtable-ref path (ref body "on") #f) (hashtable-ref taken (ref body "on") #f)))
            (member type '("setting" "told")))))
    (define going-on (filter (lambda (c) (member (call-id c) (branch-begun b))) (state-background s)))
    (define told
      (string-append "This conversation is a copy of another. " not-undone
        (if (null? going-on) ""
            (format " These commands go on there, and you will not be told of their end:~{ ~a~}."
              (map call-id going-on)))
        " Agents that you began before this point answer there and not to you."))
    (append
      (map (lambda (r)
             (if (= (vector-ref r 0) 1)
                 (list "created" "chai:created"
                   `(("copy-of" . ,id)
                     ,@(remp (lambda (f) (member (car f) '("parent" "depth" "copy-of"))) (vector-ref r 4)))
                   1 (vector-ref r 3))
                 (list (vector-ref r 1) (vector-ref r 2) (vector-ref r 4) (vector-ref r 0) (vector-ref r 3))))
           (filter of? records))
      (list (list "forked" #f `(("at" . ,to) ("told" . ,told)))))))
