(import (chezscheme) (test) (support) (scripted) (ai) (chai engine) (chai plugin)
  (only (ai format) request-system) (only (chai engine system) pause! path-join) (only (chai engine json) items))

(define gone-back "were not changed back")

(define (sent script) (shown (car (script-requests script))))
;; Without what the model was told of moves.
(define (said script)
  (map (lambda (m) (if (and (pair? m) (eq? (car m) 'told)) 'told m)) (sent script)))

(define act (tool "act" (lambda (call) (intend! call '()) (done "acted"))))
(define look (tool "look" (lambda (call) (done "looked"))))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script engine session) (lines summary ...) (add ...) body ...)
     (let ([script (make-script lines summary ...)])
       (call-with-test-engine (scripted-plugins script add ...)
         (lambda (engine session) body ...)))]))

(define (end engine s) (get (session-state engine s) "end"))
(define (turn engine s) (get (session-state engine s) "turn"))
(define (reason engine s) (get (session-state engine s) "last-turn" "reason"))
(define (words messages) (map (lambda (m) (apply string-append (map text-content (filter text? m)))) messages))

;; Moves, waits, and gives how it moved and what the user is to say again.
(define (go engine s to . more)
  (let-values ([(moved messages) (apply move! engine s to more)])
    (wait engine s)
    (cons moved (words messages))))

(test "choosing what the user said goes to just before it, and gives it back to edit"
  (let ([engine-box #f])
    (with-script (script engine s) (`(("m1" ((call "queue")) "one")))
      ((tool "queue"
         (lambda (call)
           (send! engine-box "s" "m2" 'steer)
           (send! engine-box "s" (list (make-text "m3") (make-image "image/png" (tiny-png 3))) 'steer)
           (done "x")))
       (hook 'request "day" (lambda (session) "It is Monday.")))
      (set! engine-box engine)
      (say engine s "m0" "m1")
      ;; Those taken together come back together, images included.
      (let-values ([(moved messages) (move! engine s (said-id engine s "m3"))])
        (check-equal? 'now moved)
        (check-equal? '("m2" "m3") (words messages))
        (check (image? (cadr (cadr messages)))))
      ;; What the program told the model stays before the place.
      (check-equal? "instruction"
        (get (find (lambda (r) (equal? (get r "id") (get (record-of engine s "moved") "parent"))) (records engine s))
          "type"))
      (say engine s "n")
      (check-equal? '(told "m0" (reply "ok m0") told "m1" (reply "" "queue") (result "x" #f) told told "n")
        (said script))
      (check-equal? '(now "m1") (go engine s (said-id engine s "m1")))
      (check-equal? 'out-of-date (call-refused (lambda () (move! engine s "no such")))))))

(test "choosing the first message gives an empty conversation in the context there was"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1")
    (check-equal? '(now "m0") (go engine s (said-id engine s "m0")))
    (check-equal? (get (record-of engine s "context-opened") "id") (get (record-of engine s "moved") "parent"))
    (say engine s "n")
    (check-equal? '("n") (sent script))
    (check-equal? 1 (count-of "context-opened" engine s))))

(test "choosing a reply or a result continues after it, and never between a call and its result"
  (with-script (script engine s) ('(("m0" ((call "act") (call "act")) ((call "act")) "end"))) (act)
    (say engine s "m0" "m1")
    (let ([second (get (record-of engine s "tool-result" 1) "id")])
      (for-each
        (lambda (chosen)
          (check (memq (car (go engine s chosen)) '(now nowhere)))
          (check-equal? second (get (record-of engine s "moved") "parent")))
        (list (get (record-of engine s "message" 0) "id") (get (record-of engine s "tool-result" 0) "id") second
          (get (record-of engine s "tool-started" 0) "id"))))
    (go engine s (get (record-of engine s "message" 2) "id"))
    (say engine s "n")
    (check-equal?
      '("m0" (reply "" "act" "act") (result "acted" #f) (result "acted" #f) (reply "" "act") (result "acted" #f)
        (reply "end") "n")
      (sent script))))

(test "a question can be asked again for another answer"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1")
    (go engine s (get (record-of engine s "model-started" 0) "id"))
    (continue! engine s)
    (wait engine s)
    (check-equal? '("m0") (sent script))
    (check-equal? 3 (count-of "message" engine s))))

(test "choosing where one is does nothing"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1")
    (let ([n (length (records engine s))])
      (check-equal? '(nowhere) (go engine s (end engine s)))
      (check-equal? '(nowhere) (go engine s (get (record-of engine s "message") "id")))
      (go engine s (said-id engine s "m1"))
      (check-equal? '(nowhere "m1") (go engine s (said-id engine s "m1")))
      (check-equal? (+ n 1) (length (records engine s))))))

(test "choosing where one is does nothing, however often the model was told of moves there"
  (with-script (script engine s) ('(("m1" ((call "act")) "one"))) (act)
    (say engine s "m0" "m1")
    (go engine s (said-id engine s "m1"))
    (let ([told (end engine s)])
      (say engine s "m1")
      (check-equal? '(now) (go engine s told))
      (check-equal? '(nowhere) (go engine s told))
      (check-equal? 2 (count-of "moved" engine s)))))

(test "a move can be undone, and nothing is rewritten"
  (with-script (script engine s) ('(("m1" ((call "act")) "one"))) (act)
    (say engine s "m0" "m1" "m2" "m3")
    (let ([before (records engine s)] [old-end (end engine s)] [old (sent script)])
      (go engine s (said-id engine s "m3"))
      (go engine s (said-id engine s "m1"))
      (say engine s "n")
      (let ([other-end (end engine s)])
        (go engine s old-end)
        (check-equal? before (list-head (records engine s) (length before)))
        (say engine s "m4")
        (check-equal? (append old '((reply "ok m3") "m4")) (sent script))
        (go engine s other-end)
        (say engine s "n2")
        (check-equal? '("m0" (reply "ok m0") told "n" (reply "ok n") "n2") (said script))))))

(test "a summary of the branch left is put where the conversation goes on, and paid for"
  (with-script (script engine s) ('(("m1" ((call "act")) "one"))) (act)
    (say engine s "m0" "m1")
    (let ([before (get (vector-ref (get (session-state engine s) "spent") 0) "output")])
      (check-equal? '(after-summary "m1") (go engine s (said-id engine s "m1") '((summary . #t))))
      (check-equal? "SUMMARY" (get (last-body engine s "moved") "summary"))
      (check-equal? 5 (get (last-body engine s "moved") "usage" "output"))
      (check-equal? (+ before 5) (get (vector-ref (get (session-state engine s) "spent") 0) "output")))
    (say engine s "n")
    (let ([told (cadr (caddr (sent script)))])
      (check (contains? told gone-back))
      (check (contains? told "SUMMARY")))
    (check-equal? '("m0" (reply "ok m0") told "n") (said script))))

(define (left script) (car (sent script)))

(test "a summary covers what is left back to where the branches part, and no further"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1" "m2")
    (let ([first (end engine s)])
      (go engine s (said-id engine s "m2") '((summary . #t)))
      (check (contains? (left script) "[User]: m2"))
      (check (not (contains? (left script) "[User]: m1")))
      (say engine s "n")
      (go engine s (said-id engine s "m1") '((summary . "Only the names of files.")))
      (check (contains? (left script) "Only the names of files."))
      (check (contains? (left script) "[User]: n"))
      ;; What had been summarised goes on in the next summary.
      (check (contains? (left script) "SUMMARY"))
      (say engine s "p")
      (go engine s first '((summary . #t)))
      (check (contains? (left script) "[User]: p"))
      (check (not (contains? (left script) "[User]: m1"))))))

;; What a client draws from: it must not take these for a reply and a turn of
;; the agent's, also when the request before them is on another page.
(define (check-told-as-a-summary engine s)
  (define (purposes records) (map (lambda (r) (list (get r "type") (get r "purpose"))) records))
  (define expected '(("message-abandoned" "branch-summary") ("turn-ended" "branch-summary")))
  (define (last-two all) (list-tail all (- (length all) 2)))
  (let-values ([(records before) (session-history engine s #f 2)])
    (check-equal? expected (map (lambda (r) (list (get r "type") (get r "body" "purpose"))) records)))
  (check-equal? expected (last-two (purposes (vector->list (get (session-tree engine s #t) "nodes")))))
  (check-equal? "branch-summary" (get (session-state engine s) "last-turn" "purpose")))

(define (check-moves-nothing how summary)
  (test (string-append "a summary that " how " moves nothing")
    (with-script (script engine s) ('() summary) ()
      (say engine s "m0" "m1")
      (let ([here (end engine s)])
        (check-equal? 'after-summary (car (go engine s (said-id engine s "m1") '((summary . #t)))))
        (check-equal? "failed" (reason engine s))
        (check-told-as-a-summary engine s)
        (check-equal? 0 (count-of "moved" engine s))
        (say engine s "m2")
        (check-equal? #f (get (session-state engine s) "last-turn" "purpose"))
        (check-equal? '("m0" (reply "ok m0") "m1" (reply "ok m1") "m2") (sent script))))))
(check-moves-nothing "fails" '((fail bad-request "no" #f)))
(check-moves-nothing "is cut" '("half" (stop length)))
(check-moves-nothing "is empty" '(""))
(check-moves-nothing "calls a tool" '((call "act")))

(define (moving? engine s) (equal? "moving" (get (session-state engine s) "reason")))

(test "a cancelled summary moves nothing"
  (with-script (script engine s) ('() '((slowly 500 5))) ()
    (say engine s "m0" "m1")
    (move! engine s (said-id engine s "m1") '((summary . #t)))
    (eventually "the summary is asked for"
      (lambda () (equal? "branch-summary" (get (last-body engine s "model-started") "purpose"))))
    (cancel-turn! engine s)
    (wait engine s)
    (check-equal? "cancelled" (reason engine s))
    (check-told-as-a-summary engine s)
    (check-equal? 0 (count-of "moved" engine s))))

(test "nobody moves while the session works, or from an end that is no longer the end"
  (with-script (script engine s) ('(("m2" ((slowly 200 5)))) '((slowly 40 5))) ()
    (say engine s "m0" "m1")
    (let ([to (said-id engine s "m1")] [old (end engine s)])
      (send! engine s "m2")
      (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
      (check-equal? 'working (call-refused (lambda () (move! engine s to))))
      (cancel-turn! engine s)
      (wait engine s)
      (check-equal? 'out-of-date (call-refused (lambda () (move! engine s to `((from . ,old))))))
      (move! engine s to '((summary . #t)))
      (eventually "it moves" (lambda () (moving? engine s)))
      (check-equal? 'working (call-refused (lambda () (move! engine s to))))
      (check-equal? 'out-of-date (call-refused (lambda () (compact! engine s))))
      (wait engine s)
      (check-equal? 1 (count-of "moved" engine s)))))

(test "a message sent during a summary goes to the new place"
  (with-script (script engine s) ('() '((slowly 60 5))) ()
    (say engine s "m0" "m1")
    (move! engine s (said-id engine s "m1") '((summary . #t)))
    (send! engine s "n")
    (send! engine s "n2" 'steer)
    (wait engine s)
    (check-equal? '("m0" (reply "ok m0") told "n" "n2") (said script))))

(test "when the move fails such a message waits, for the user to go on or to move again"
  (for-each
    (lambda (go-on)
      (with-script (script engine s) ('() '((slowly 20 5) (fail bad-request "no" #f))) ()
        (say engine s "m0" "m1")
        (move! engine s (said-id engine s "m1") '((summary . #t)))
        (send! engine s "n")
        (check-equal? 'waiting (wait engine s))
        (check (contains? (get (session-state engine s) "reason") "the move failed"))
        (case go-on
          [(continue) (continue! engine s)]
          [(move) (move! engine s (said-id engine s "m1"))]
          [else (take-back! engine s)])
        (check-equal? 'idle (wait engine s))
        (check-equal?
          (case go-on
            [(continue) '("m0" (reply "ok m0") "m1" (reply "ok m1") "n")]
            [(move) '("m0" (reply "ok m0") "n")]
            [else #f])
          (and (not (eq? go-on 'take-back)) (sent script)))))
    '(continue move take-back)))

;; Runs BODY in a session in which "later" waits after a failed turn.
(define-syntax with-held-message
  (syntax-rules ()
    [(_ (script engine s) (summary ...) body ...)
     (with-script (script engine s) ('(("bad" ((slowly 20 5) (fail quota "no" #f)))) summary ...) ()
       (say engine s "m0")
       (send! engine s "bad")
       (send! engine s "later")
       (check-equal? 'waiting (wait engine s))
       (forget-requests! script)
       body ...)]))
(define (check-it-waits script engine s)
  (check-equal? 'waiting (wait engine s))
  (check (contains? (get (session-state engine s) "reason") "did not end well"))
  (check (not (exists (lambda (request) (member "later" (shown request))) (script-requests script)))))

(test "a move asks nothing of the model, also when a message was held after a failed turn"
  (with-held-message (script engine s) ()
    (check-equal? 'now (car (go engine s (said-id engine s "m0"))))
    (check-it-waits script engine s)
    (check-equal? '() (script-requests script))
    (continue! engine s)
    (check-equal? 'idle (wait engine s))
    (check-equal? '("later") (sent script)))
  (with-held-message (script engine s) ()
    (check-equal? 'after-summary (car (go engine s (said-id engine s "bad") '((summary . #t)))))
    (check-equal? 1 (count-of "moved" engine s))
    (check-it-waits script engine s)
    (check-equal? '("later") (words (take-back! engine s)))
    (check-equal? 'idle (wait engine s)))
  (with-held-message (script engine s) ('((slowly 40 5) (fail bad-request "no" #f)))
    (move! engine s (said-id engine s "bad") '((summary . #t)))
    (check-equal? "moving" (get (session-state engine s) "reason"))
    (check-equal? 'working (call-refused (lambda () (move! engine s (said-id engine s "m0")))))
    (check-it-waits script engine s)
    (check-equal? 'now (car (go engine s (said-id engine s "m0"))))
    (check-it-waits script engine s)))

(test "after a move that failed another with a summary takes along what waits"
  (with-script (script engine s) ('() '((tries ((slowly 20 5) (fail bad-request "no" #f)) "SUMMARY"))) ()
    (say engine s "m0" "m1")
    (move! engine s (said-id engine s "m1") '((summary . #t)))
    (send! engine s "n")
    (check-equal? 'waiting (wait engine s))
    (move! engine s (said-id engine s "m1") '((summary . #t)))
    (check-equal? 'idle (wait engine s))
    (check-equal? '("m0" (reply "ok m0") told "n") (said script))))

(test "a cancel first, and then a move, whatever the turn waited for"
  (with-script (script engine s) ('(("m1" ((call "look")) "one"))) (look (hook 'call "asks" (lambda (call judged) (ask "?"))))
    (say engine s "m0")
    (send! engine s "m1")
    (wait engine s)
    (check-equal? 'working (call-refused (lambda () (move! engine s (said-id engine s "m0")))))
    (send! engine s "m2")
    (check-equal? '("m2") (words (cancel-turn! engine s)))
    (wait engine s)
    (check-equal? '(now "m1") (go engine s (said-id engine s "m1")))
    ;; It was taken back, so it was never part of the conversation.
    (check-equal? 'out-of-date (call-refused (lambda () (move! engine s (said-id engine s "m2")))))
    (say engine s "n")
    ;; Nothing ran, so there is nothing to tell.
    (check-equal? '("m0" (reply "ok m0") "n") (sent script))))

(test "a move asks the model nothing, and only a continue goes on from inside a turn"
  (with-script (script engine s) ('(("m0" ((call "look")) ((call "look")) "end"))) (look)
    (say engine s "m0" "m1")
    (let ([asked (length (script-requests script))])
      (go engine s (get (record-of engine s "tool-result" 0) "id"))
      (pause! 50)
      (check-equal? asked (length (script-requests script)))
      (check (not (get (session-state engine s) "open"))))
    (continue! engine s)
    (wait engine s)
    (check-equal? "end" (last-reply engine s))
    (go engine s (said-id engine s "m1"))
    (check-equal? 'out-of-date (call-refused (lambda () (continue! engine s))))))

(test "settings, the name and the queue's turn number stay as they are now"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1")
    (change-settings! engine s '((model . "m2") (effort . high) (name . "One")))
    (say engine s "m2")
    (let ([turns (turn engine s)])
      (go engine s (said-id engine s "m1"))
      (check-equal? (+ turns 1) (turn engine s)))
    (check-equal? '("m2" "high" "One")
      (map (lambda (name) (get (session-state engine s) "settings" name)) '("model" "effort" "name")))
    (say engine s "n")
    ;; On this branch the model was not told of the effort yet.
    (check-equal? '("m0" (reply "ok m0") (effort high) "n") (sent script))))

(test "a compaction belongs to its branch"
  (let ([long (make-string 2000 #\b)])
    (with-script (script engine s) (`(("m0" ,long) ("m1" ,long) ("m2" ,long))) ()
      (say engine s "m0" "m1" "m2")
      (compact! engine s)
      (wait engine s)
      (say engine s "m3")
      (let ([after (sent script)] [here (end engine s)])
        (check-equal? "Summary of the conversation so far:\nSUMMARY" (car after))
        (go engine s (said-id engine s "m2"))
        (say engine s "n")
        (check-equal? `("m0" (reply ,long) "m1" (reply ,long) "n") (sent script))
        (go engine s here)
        (say engine s "m4")
        (check-equal? (append after '((reply "ok m3") "m4")) (sent script))))))

(define (labels engine s)
  (filter cdr (map (lambda (n) (cons (get n "id") (get n "label"))) (vector->list (get (session-tree engine s) "nodes")))))

(test "labels are set, changed and taken away, stay on every branch, and are not sent"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1")
    (let ([m0 (said-id engine s "m0")] [m1 (said-id engine s "m1")])
      (label! engine s m0 "LABEL a")
      (label! engine s m0 "LABEL b")
      (label! engine s m1 "LABEL c")
      (label! engine s m1 #f)
      (check-equal? (list (cons m0 "LABEL b")) (labels engine s))
      (check-equal? 'out-of-date (call-refused (lambda () (label! engine s "none" "x"))))
      (label! engine s m1 "LABEL d")
      (go engine s m1)
      (say engine s "n")
      (check-equal? (list (cons m0 "LABEL b") (cons m1 "LABEL d")) (labels engine s))
      (check (not (exists (lambda (m) (and (string? m) (contains? m "LABEL"))) (sent script)))))))

(test "a client can draw the whole tree, and choose any part of it"
  (with-script (script engine s) ('(("m0" ((call "look")) "zero"))) (look)
    (say engine s "m0" "m1")
    (for-each (lambda (text) (go engine s (said-id engine s "m1")) (say engine s text)) '("n0" "n1" "n2"))
    (let* ([tree (session-tree engine s)] [nodes (vector->list (get tree "nodes"))])
      (define (children id) (filter (lambda (n) (equal? (get n "parent") id)) nodes))
      (check-equal? '("m0") (map (lambda (n) (get n "text")) (children #f)))
      (check-equal? '("user-message" "message" "tool-result" "message")
        (map (lambda (n) (get n "type")) (list-head nodes 4)))
      (check-equal? "look" (get (vector-ref (get (cadr nodes) "calls") 0) "name"))
      (check-equal? '("m1" "n0" "n1" "n2")
        (map (lambda (n) (get n "text")) (children (get (cadddr nodes) "id"))))
      (check-equal? (get (record-of engine s "message") "id") (get tree "at"))
      (for-each (lambda (n) (go engine s (get n "id"))) nodes))))

(define (texts records)
  (fold-right
    (lambda (r rest)
      (if (equal? (get r "type") "user-message")
          (cons (get (vector-ref (get r "body" "parts") 0) "text") rest)
          rest))
    '() records))

(test "history follows the branch, page by page"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1" "m2" "m3")
    (let ([old (end engine s)])
      (define (whole from limit)
        (let loop ([end from] [found '()])
          (let-values ([(records before) (session-history engine s end limit)])
            (check (<= (length records) (* 2 limit)))
            (if before (loop before (append records found)) (append records found)))))
      (go engine s (said-id engine s "m2"))
      (say engine s "n0" "n1")
      (for-each
        (lambda (limit)
          (check-equal? '("m0" "m1" "n0" "n1") (texts (whole #f limit)))
          (check-equal? '("m0" "m1" "m2" "m3") (texts (whole old limit))))
        '(1 3 7 1000)))))

(test "a plugin's data follows the branch, in a fork too"
  (let ([note (tool "note"
                (lambda (call)
                  (let* ([session (call-session call)] [old (or (branch-data session "notes") "")])
                    (save-branch-data! session "notes" (string-append old (call-argument call "text")))
                    (done (branch-data session "notes")))))])
    (with-script (script engine s)
      ('(("a" ((call "note" ("text" . "a")))) ("b" ((call "note" ("text" . "b"))))
         ("c" ((call "note" ("text" . "c")))) ("d" ((call "note" ("text" . "d"))))))
      (note)
      (say engine s "a" "b")
      (go engine s (said-id engine s "b"))
      (say engine s "c")
      (check-equal? '("a" "ab" "ac") (map caddr (results engine s)))
      (let-values ([(fork messages) (fork-session! engine s (said-id engine s "b"))])
        (check-equal? '("b") (words messages))
        (say engine fork "d")
        (check-equal? "ad" (caddr (car (reverse (results engine fork)))))))))

(test "files stay as they are, and the model is told so once on each branch"
  (with-script (script engine s) ('(("m1" ((call "act")) "one"))) (act)
    (say engine s "m0" "m1" "m2")
    ;; Nothing was changed after this place.
    (go engine s (said-id engine s "m2"))
    (check (not (get (last-body engine s "moved") "told")))
    (go engine s (said-id engine s "m1"))
    (check (contains? (get (last-body engine s "moved") "told") gone-back))
    (say engine s "n" "n2")
    (check-equal? '("m0" (reply "ok m0") told "n" (reply "ok n") "n2") (said script))
    ;; Before the place where it was told, it must be told again.
    (go engine s (said-id engine s "m0"))
    (say engine s "o")
    (check-equal? '(told "o") (said script))
    ;; So must a fork from there, and a move in the fork, which has not the
    ;; change itself.
    (let-values ([(fork messages) (fork-session! engine s (said-id engine s "m1"))])
      (say engine fork "p")
      (check-equal? '("m0" (reply "ok m0") told "p") (said script))
      (go engine fork (said-id engine fork "m0"))
      (say engine fork "q")
      (check-equal? '(told "q") (said script)))))

(define (path-records engine s id)
  (let ([all (records engine s)])
    (let loop ([id id] [path '()])
      (if id
          (let ([r (find (lambda (r) (equal? (get r "id") id)) all)]) (loop (get r "parent") (cons r path)))
          path))))
(define (without-n records) (map (lambda (r) (remp (lambda (f) (equal? (car f) "n")) r)) records))

(test "a fork copies one branch, with its labels, settings and compaction, and spends for itself"
  (let ([long (make-string 2000 #\b)])
    (with-script (script engine s) (`(("m0" ,long) ("m1" ((call "act")) ,long) ("m2" ,long) ("n1" ((call "act")) "n"))) (act)
      (say engine s "m0" "m1" "m2")
      (compact! engine s)
      (wait engine s)
      (say engine s "m3")
      (let ([old (end engine s)])
        (label! engine s (said-id engine s "m3") "here")
        (label! engine s (said-id engine s "m0") "start")
        (go engine s (said-id engine s "m1") '((summary . #t)))
        (say engine s "n1" "n2")
        (label! engine s (said-id engine s "n2") "other")
        (change-settings! engine s '((name . "N")))
        (for-each
          (lambda (at labels text)
            (define id (string-append "f" (car labels) (number->string (length text))))
            (let-values ([(fork messages) (fork-session! engine s at id)])
              (check-equal? text (words messages))
              (let* ([copy (records engine fork)] [forked (car (reverse copy))] [place (get forked "parent")])
                (check-equal? "forked" (get forked "type"))
                (check-equal? (iota (length copy)) (map (lambda (r) (- (get r "n") 1)) copy))
                (check-equal? (without-n (path-records engine s place)) (without-n (path-records engine fork place)))
                (check-equal? labels
                  (sort string<? (map (lambda (b) (get b "text")) (bodies engine fork "label"))))
                (check-equal? "N" (get (session-state engine fork) "settings" "name"))
                (check-equal? '#() (get (session-state engine fork) "spent")))
              (say engine fork "p")
              (check-equal? "ok p" (last-reply engine fork))
              (go engine fork (said-id engine fork "m0"))
              (say engine fork "q")
              (let-values ([(again messages) (fork-session! engine fork)])
                (say engine again "r")
                (check-equal? '(told "q" (reply "ok q") "r") (said script)))))
          (list #f old (said-id engine s "n2")) '(("other" "start") ("here" "start") ("start")) '(() () ("n2")))
        (delete-session! engine s)
        (say engine "fother0" "alone")
        (check-equal? "ok alone" (last-reply engine "fother0"))))))

(test "a session can be forked at a place behind it while it works, and not inside a call"
  (define-gate open! wait-at)
  (with-script (script engine s) ('(("m1" ((call "waits")) "one"))) ((tool "waits" (lambda (call) (wait-at) (done "x"))))
    (say engine s "m0")
    (let ([behind (end engine s)])
      (send! engine s "m1")
      (eventually "it runs" (lambda () (equal? "tools" (get (session-state engine s) "reason"))))
      (check-equal? 'out-of-date (call-refused (lambda () (fork-session! engine s))))
      (let-values ([(fork messages) (fork-session! engine s behind)])
        (say engine fork "p")
        (check-equal? '("m0" (reply "ok m0") "p") (sent script))))
    (open!)
    (wait engine s)))

(test "a session without a word can be forked"
  (with-script (script engine s) ('()) ()
    (let-values ([(fork messages) (fork-session! engine s)])
      (say engine fork "p")
      (check-equal? '("p") (sent script)))))

(test "the prompt stays the same across moves, in the one context"
  (with-script (script engine s) ('()) ((lambda () (register-prompt-section! "time" (lambda (session) (gensym->unique-string (gensym))))))
    (say engine s "m0" "m1" "m2")
    (for-each (lambda (m) (go engine s (said-id engine s m)) (say engine s "n")) '("m2" "m1" "m0"))
    (check-equal? 1 (count-of "context-opened" engine s))
    (let ([systems (map request-system (script-requests script))])
      (check (for-all (lambda (system) (equal? system (car systems))) systems)))))

(test "what a move is asked for wrongly is refused"
  (with-script (script engine s) ('()) ()
    (say engine s "m0")
    (for-each
      (lambda (options) (check-raises assertion-violation? (move! engine s (said-id engine s "m0") options)))
      '(#t ((sumary . #t)) ((from . 5)) ((summary . 5)) ((request . 5)) (summary)))))

(test "a move asked for twice is made once"
  (with-script (script engine s) ('()) ()
    (say engine s "m0" "m1" "m2")
    (let ([old (end engine s)] [m0 (said-id engine s "m0")] [m1 (said-id engine s "m1")])
      (check-equal? '(now "m1") (go engine s m1 `((from . ,old) (request . "r1"))))
      (say engine s "n")
      (check-equal? '(now "m1") (go engine s m1 `((from . ,old) (request . "r1"))))
      (let ([here (end engine s)])
        (check-equal? '(after-summary "m0") (go engine s m0 `((from . ,here) (summary . #t) (request . "r2"))))
        (check-equal? '(after-summary "m0") (go engine s m0 `((from . ,here) (summary . #t) (request . "r2")))))
      (check-equal? 2 (count-of "moved" engine s))
      (check-equal? 1 (count-of "summary-asked" engine s)))))

(test "a cancel or a continue that comes after a move stops and starts nothing"
  (with-script (script engine s) ('(("m0" ((fail quota "no" #f))) ("n" ((slowly 20 5))))) ()
    (say engine s "m0" "m1")
    (let ([failed (get (record-of engine s "turn-ended" 0) "id")] [turns (turn engine s)])
      (go engine s failed)
      (check-equal? 'out-of-date (call-refused (lambda () (continue! engine s turns))))
      (send! engine s "n")
      (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
      (cancel-turn! engine s turns)
      (wait engine s)
      (check-equal? "done" (reason engine s)))))
