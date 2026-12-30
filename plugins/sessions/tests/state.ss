#!chai
(import (chai) (test) (prefix (sessions state) state:))

(define (records . entries)
  (let loop ([entries (cons '("created" (("folder" . "/w"))) entries)] [n 1] [s state:empty-state])
    (if (null? entries)
        s
        (loop (cdr entries) (+ n 1) (state:advance s n (car (car entries)) #f (cadr (car entries)))))))

(define message '("message" (("from" . "user") ("text" . "hello"))))
(define asked '("asked" (("takes" . #(2)) ("turn" . 3))))
(define (reply . names)
  `("reply" (("asked" . 3) ("tokens" . 1) ("stop" . ,(if (null? names) "end" "tool-calls"))
             ("parts" . ,(list->vector
                           (cons '(("type" . "text") ("text" . "t"))
                             (map (lambda (name) `(("type" . "tool-call") ("name" . ,name) ("arguments" . "{}"))) names)))))))
(define (ended call) `("ended" (("call" . ,call) ("outcome" . "done") ("text" . "r"))))

(test "a turn goes from the inbox to the model, through its calls, to its end"
  (check-equal? '(rest) (state:next-step (records)))
  (check-equal? '(ask) (state:next-step (records message)))
  (let ([s (records message asked (reply "bash" "ask"))])
    (check-equal? 'run (car (state:next-step s)))
    (check-equal? '("4.1" "4.2") (map state:call-id (state:open-calls s))))
  (check-equal? '(ask) (state:next-step (records message asked (reply "bash") (ended "4.1"))))
  (check-equal? '(end "done") (state:next-step (records message asked (reply)))))

(test "the model is shown a call's results in the calls' order, once all have ended"
  (let ([s (records message asked (reply "a" "b") (ended "4.2"))])
    (check-equal? '("user" "assistant") (map (lambda (i) (state:ref (cdr i) "role")) (state:items s))))
  (let ([s (records message asked (reply "a" "b") (ended "4.2") (ended "4.1"))])
    (check-equal? '("4.1" "4.2") (map (lambda (i) (state:ref (cdr i) "call")) (cddr (state:items s))))))

(test "a record that cannot follow the others raises"
  (define (refused . entries) (guard (c [#t #t]) (apply records entries) #f))
  (check (refused message asked (reply "a") '("turn-ended" (("why" . "done") ("waits" . #f)))))
  (check (refused message asked (reply) (ended "4.1")))
  (check (refused '("reply" (("asked" . 9) ("parts" . #()) ("stop" . "end") ("tokens" . 0)))))
  (check (refused message asked (reply "a") (ended "4.1") '("summary" (("text" . "s") ("from" . 5) ("tokens" . 0))))))

(test "after several ends of Chai with nothing achieved, a session is left as it is"
  (let ([s (apply records message asked (reply "bash") (make-list 6 '("restarted" ())))])
    (check-equal? '(end "Chai ended several times while this went on") (state:next-step s))))
