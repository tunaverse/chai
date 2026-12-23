(import (chezscheme) (test) (support) (scripted) (ai) (chai engine) (chai plugin) (only (chai engine system) pause!)
  (only (ai format) request-messages) (only (chai engine store) save! draft)
  (chai engine presence) (only (chai engine client-tools) client-patience) (only (chai engine core) engine-store engine-presence))

(define echo
  (make-agent-tool "echo" "Say it back" '()
    (lambda (call) (done (or (call-argument call "text") "nothing")))))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script engine session) lines more body ...)
     (let ([script (make-script lines)])
       (call-with-test-engine (apply scripted-plugins script more)
         (lambda (engine session) body ...)))]))

(define (text-of content) (apply string-append (map text-content content)))

(define plain (list (lambda () (register-tool! echo))))

(test "the calls of a reply run, their results go back, and a reply without calls ends the turn"
  (with-script (script engine s)
    '(("go" ((call "echo" ("text" . "a")) (call "echo" ("text" . "b"))) "done"))
    plain
    (say engine s "go")
    (check-equal? "done" (last-reply engine s))
    (check-equal?
      '("created" "user-message" "settings" "context-opened" "model-started" "message" "tool-result"
        "tool-result" "model-started" "message" "turn-ended")
      (types engine s))
    (let ([shown (shown (car (script-requests script)))])
      (check-equal? '("go" (reply "" "echo" "echo")) (list-head shown 2))
      (check-equal? '("a" "b") (sort string<? (map cadr (list-tail shown 2)))))
    (check-equal? "done" (get (last-body engine s "turn-ended") "reason"))))

(test "vendors repeat their call ids, and ours do not"
  (with-script (script engine s)
    '(("go" ((call "echo" ("text" . "a")) (call "echo" ("text" . "b"))) ((call "echo" ("text" . "c"))) "x"))
    plain
    (say engine s "go")
    (let ([ids (map (lambda (b) (get b "call")) (bodies engine s "tool-result"))])
      (check-equal? 3 (length ids))
      (check (not (member (car ids) (cdr ids))))
      (check (not (equal? (cadr ids) (caddr ids)))))))

(test "a reply cut at the output limit runs none of its calls, and the model is told"
  (with-script (script engine s)
    '(("go" ((call "echo" ("text" . "a")) (stop length)) "smaller"))
    plain
    (say engine s "go")
    (check-equal? '("not-run") (map cadr (results engine s)))
    (check (contains? (caddr (car (results engine s))) "output limit"))
    (check-equal? "smaller" (last-reply engine s))))

(test "a cut reply without calls ends the turn as cut"
  (with-script (script engine s) '(("go" ("half" (stop length)))) '()
    (say engine s "go")
    (check-equal? "cut" (get (last-body engine s "turn-ended") "reason"))
    (say engine s "more")
    (check-equal? "done" (get (last-body engine s "turn-ended") "reason"))))

(test "compacting after a cut reply is not itself cut"
  (with-script (script engine s) '(("one" "first") ("go" ("half" (stop length)))) '()
    (say engine s "one" "go")
    (compact! engine s)
    (wait engine s)
    (check-equal? "done" (get (last-body engine s "turn-ended") "reason"))))

(test "a refusal ends the turn as refused, with the vendor's words"
  (with-script (script engine s) '(("go" ((fail refusal "not that" #f)))) '()
    (say engine s "go")
    (check-equal? '("refused" "not that")
      (let ([b (last-body engine s "turn-ended")]) (list (get b "reason") (get b "message"))))))

(test "an empty reply is asked for again, four times in all"
  (with-script (script engine s) '(("go" ("")) ("again" ((tries ("") "there")))) '()
    (say engine s "go")
    (check-equal? "failed" (get (last-body engine s "turn-ended") "reason"))
    (check-equal? 4 (count-of "model-started" engine s))
    (say engine s "again")
    (check-equal? "there" (last-reply engine s))))

(test "a turn stops after as many replies as the user allows, and can be continued"
  (with-script (script engine s)
    '(("go" ((call "echo")) ((call "echo")) ((call "echo")) ((call "echo")) "end"))
    plain
    (change-settings! engine s '((steps . 2)))
    (say engine s "go")
    (check-equal? "limit" (get (last-body engine s "turn-ended") "reason"))
    (check-equal? 2 (count-of "message" engine s))
    (check-equal? 2 (count-of "tool-result" engine s))
    (continue! engine s)
    (wait engine s)
    (check-equal? 4 (count-of "message" engine s))
    (change-settings! engine s '((steps . #f)))
    (continue! engine s)
    (wait engine s)
    (check-equal? "end" (last-reply engine s))))

(test "a passing failure is tried again, four times in all, and others are not"
  (with-script (script engine s)
    '(("a" ((tries ((fail server "busy" #t)) ((fail server "busy" #t)) ((fail server "busy" #t)) "ok a")))
      ("b" ((fail server "busy" #t)))
      ("c" ((fail authentication "bad key" #f))))
    '()
    (say engine s "a")
    (check-equal? "ok a" (last-reply engine s))
    (check-equal? '(1 2 3 4) (map (lambda (b) (get b "attempt")) (bodies engine s "model-started")))
    (say engine s "b")
    (check-equal? 8 (count-of "model-started" engine s))
    (say engine s "c")
    (check-equal? 9 (count-of "model-started" engine s))
    (check-equal? '("failed" "bad key")
      (let ([b (last-body engine s "turn-ended")]) (list (get b "reason") (get b "message"))))))

(test "a failed turn can be taken up again"
  (with-script (script engine s)
    '(("go" ((tries ((fail authentication "bad key" #f)) "fine")))) '()
    (say engine s "go")
    (check-equal? "failed" (get (last-body engine s "turn-ended") "reason"))
    (continue! engine s)
    (wait engine s)
    (check-equal? "fine" (last-reply engine s))
    (check-equal? 'out-of-date (call-refused (lambda () (continue! engine s))))
    (check-equal? 'out-of-date (call-refused (lambda () (continue! engine s 1))))))

(test "what failed and cut attempts used is counted"
  (with-script (script engine s) '(("a" ((tries ("half" (fail server "busy" #t)) "ok")))) '()
    (say engine s "a")
    (check-equal? '(#(20 2 4 10))
      (map (lambda (e) (vector (get e "uncached") (get e "cache-read") (get e "cache-write") (get e "output")))
           (vector->list (get (session-state engine s) "spent"))))))

(test "a steer joins before the next request, and each follow-up has a turn of its own"
  (let* ([engine-box (box #f)]
         [slow (make-agent-tool "slow" "" '()
                 (lambda (call)
                   (let ([engine (unbox engine-box)])
                     (send! engine "s" "f1")
                     (send! engine "s" "steer" 'steer)
                     (send! engine "s" "f2"))
                   (done "slept")))])
    (with-script (script engine s) '(("go" ((call "slow")) "one"))
      (list (lambda () (register-tool! slow)))
      (set-box! engine-box engine)
      (say engine s "go")
      (check-equal? '(1 1 1 1)
        (map (lambda (b) (vector-length (get b "takes"))) (bodies engine s "model-started")))
      (check-equal? 3 (count-of "turn-ended" engine s))
      (check-equal?
        '("go" (reply "" "slow") (result "slept" #f) "steer" (reply "ok steer") "f1" (reply "ok f1") "f2")
        (shown (car (script-requests script)))))))

(test "a failed turn does not start what waits, and says that it waits"
  (let* ([engine-box (box #f)]
         [script (make-script
                   `(("go" ((do ,(lambda () (send! (unbox engine-box) "s" "next"))) (fail quota "no money" #f)))))])
    (call-with-test-engine (scripted-plugins script)
      (lambda (engine s)
        (set-box! engine-box engine)
        (send! engine s "go")
        (check-equal? 'waiting (wait engine s))
        (check-equal? 1 (count-of "model-started" engine s))
        (check-equal? 1 (vector-length (get (session-state engine s) "queue")))
        ;; Taking it back leaves nothing to wait for.
        (check-equal? '("next") (map text-of (take-back! engine s)))
        (check-equal? 'idle (wait engine s))))))

(test "what waits after a failed turn starts when the user goes on"
  (let* ([engine-box (box #f)]
         [script (make-script
                   `(("go"
                      ((tries ((do ,(lambda () (send! (unbox engine-box) "s" "next"))) (fail quota "no money" #f))
                              "paid")))))])
    (call-with-test-engine (scripted-plugins script)
      (lambda (engine s)
        (set-box! engine-box engine)
        (send! engine s "go")
        (check-equal? 'waiting (wait engine s))
        (continue! engine s)
        (check-equal? 'idle (wait engine s))
        (check-equal? '("go" (reply "paid") "next") (shown (car (script-requests script))))))))

(test "asking again with the same request does nothing, and answers as before"
  (with-script (script engine s) '(("slow" ((slowly 400 5)))) '()
    (check-equal? (send! engine s "a" 'follow-up "r1") (send! engine s "a" 'follow-up "r1"))
    (wait engine s)
    (check-equal? 1 (count-of "user-message" engine s))
    (send! engine s "slow")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
    (send! engine s "x")
    (check-equal? 1 (length (take-back! engine s "r2")))
    (send! engine s "y")
    (check-equal? 1 (length (take-back! engine s "r2")))
    (check-equal? 1 (vector-length (get (session-state engine s) "queue")))
    ;; Nothing was there to take, and what comes later stays.
    (take-back! engine s)
    (check-equal? '() (take-back! engine s "r3"))
    (send! engine s "z")
    (check-equal? '() (take-back! engine s "r3"))
    (check-equal? '("z") (map text-of (cancel-turn! engine s 2)))
    (check-equal? '("z") (map text-of (cancel-turn! engine s 2)))
    (wait engine s)
    (check-equal? '("z") (map text-of (cancel-turn! engine s 2)))
    (check-equal? 1 (count-of "cancel" engine s))))

(test "a cancel stops the reply, and the model knows what the user read of it"
  (with-script (script engine s) '(("go" ((slowly 1000 5)))) '()
    (send! engine s "go")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
    (pause! 60)
    (cancel-turn! engine s)
    (check-equal? 'idle (wait engine s))
    (check-equal? "cancelled" (get (last-body engine s "turn-ended") "reason"))
    (say engine s "next")
    (check (contains? (cadr (cadr (shown (car (script-requests script))))) "word0"))
    (check-equal? "ok next" (last-reply engine s))))

(test "a cancel while waiting to try again ends the turn"
  (with-script (script engine s) '(("go" ((fail server "busy" #t 30000)))) '()
    (send! engine s "go")
    (eventually "it waits" (lambda () (equal? "retrying" (get (session-state engine s) "reason"))))
    (cancel-turn! engine s)
    (wait engine s)
    (check-equal? "cancelled" (get (last-body engine s "turn-ended") "reason"))))

(test "a cancel before the turn has begun takes the message back"
  (let ([hold #t])
    (with-script (script engine s) '()
      (list
        (lambda ()
          (register-prompt-section! "slow" (lambda (session) (let loop () (when hold (pause! 5) (loop))) #f))))
      (send! engine s "go")
      (check-equal? '("go") (map text-of (cancel-turn! engine s)))
      (set! hold #f)
      (wait engine s)
      (check-equal? 0 (count-of "model-started" engine s)))))

(test "a cancel for a turn that has ended does nothing"
  (with-script (script engine s) '(("b" ((slowly 20 5)))) '()
    (say engine s "a")
    (send! engine s "b")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
    (check-equal? '() (cancel-turn! engine s 1))
    (wait engine s)
    (check-equal? "done" (get (last-body engine s "turn-ended") "reason"))))

(test "a message sent after a cancel starts a turn of its own"
  (let ([stubborn (make-agent-tool "stubborn" "" '()
                    (lambda (call) (intend! call '()) (pause! 200) (done "x")) #f #f)])
    (with-script (script engine s) '(("go" ((call "stubborn")))) (list (lambda () (register-tool! stubborn)))
      (send! engine s "go")
      (eventually "it runs" (lambda () (pair? (bodies engine s "tool-started"))))
      (cancel-turn! engine s)
      (send! engine s "next")
      (wait engine s)
      (check-equal? "ok next" (last-reply engine s))
      (check-equal? '("cancelled" "done") (map (lambda (b) (get b "reason")) (bodies engine s "turn-ended"))))))

(test "another model, effort or limit is for the next request"
  (with-script (script engine s) '() '()
    (say engine s "a")
    (change-settings! engine s '((model . "m2") (effort . high) (max-output . 100)))
    (say engine s "b")
    (let ([request (car (script-requests script))])
      (check-equal? '("a" (reply "ok a") (effort high) "b") (shown request))
      (check-equal? "m2" (get (last-body engine s "model-started") "model")))
    ;; A model can be told of another effort, but not of none.
    (change-settings! engine s '((effort . #f)))
    (say engine s "c")
    (check-equal? '("a" (reply "ok a") "b" (reply "ok b") "c") (shown (car (script-requests script))))
    (check-equal? "effort" (get (last-body engine s "context-opened") "why"))))

(test "the vendor's refusal of its own reasoning is remembered"
  (with-script (script engine s)
    '(("a" ((think "hm") "one"))
      ("b" ((tries ((fail vendor-data "thinking does not verify" #f)) "two"))))
    '()
    (say engine s "a" "b" "c")
    (check-equal? "ok c" (last-reply engine s))
    (check-equal? 1 (count-of "vendor-data-cut" engine s))
    (let ([replies (filter reply? (request-messages (car (script-requests script))))])
      (check (not (exists reasoning? (reply-parts (car replies))))))))

(test "a provider that raises, or is not there, fails the turn"
  (with-script (script engine s) '()
    (list (lambda () (register-provider! "broken" (make-provider "broken" (lambda (request) (error 'test "it broke"))))))
    (change-settings! engine s '((provider . "broken")))
    (say engine s "a")
    (check-equal? "failed" (get (last-body engine s "turn-ended") "reason")))
  (call-with-test-engine (lambda () (register-provider! "scripted" (script-provider (make-script '()))))
    (lambda (engine s)
      (say engine s "a")
      (check-equal? "no provider is set" (get (last-body engine s "turn-ended") "message"))
      (change-settings! engine s '((provider . "scripted")))
      (say engine s "b")
      (check-equal? "no model is set" (get (last-body engine s "turn-ended") "message")))))

(test "whenever a message comes, it is answered once or taken back once"
  (random-seed 3)
  (let ([sent '()] [back '()] [quick (tool "quick" (lambda (call) (done "x")))])
    (with-script (script engine s)
      (map (lambda (i) (list (format "m~a" i) '((call "quick")) "end")) (filter even? (iota 200)))
      (list quick)
      (do ([i 0 (+ i 1)]) ((= i 200))
        (let ([text (format "m~a" i)])
          (send! engine s text (if (= 0 (random 2)) 'steer 'follow-up))
          (set! sent (cons text sent))
          (when (= 0 (random 4)) (set! back (append (map text-of (take-back! engine s)) back)))
          (when (= 0 (random 3)) (pause! (random 12)))))
      (wait engine s)
      (let* ([texts (map (lambda (r) (cons (get r "id") (get (vector-ref (get r "body" "parts") 0) "text")))
                         (filter (lambda (r) (equal? (get r "type") "user-message")) (records engine s)))]
             [taken (apply append
                      (map (lambda (b) (map (lambda (id) (cdr (assoc id texts))) (vector->list (get b "takes"))))
                           (bodies engine s "model-started")))])
        (check-equal? (sort string<? sent) (sort string<? (append taken back))))
      ;; The last request shows each that was taken, once and in its place.
      (let ([shown (filter string? (shown (car (script-requests script))))])
        (check-equal? (length shown) (length (remp (lambda (t) (member t back)) sent)))))))

(test "tools that a client brings and takes away are told of from the next request on"
  (define lookup '(("name" . "lookup") ("description" . "") ("parameters" . (("type" . "object"))) ("client" . "c")))
  (define (offer! engine s tools)
    (save! (engine-store engine) s #f
      (list (draft "tools-offered" (list (cons "client" "c") (cons "tools" (list->vector tools)))))))
  (define (notify engine)
    (lambda (method params)
      (when (string=? method "tool-call")
        (return! (engine-presence engine) (get params "session") (get params "call") (done "found")))))
  (client-patience '(50 . 50))
  (with-script (script engine s)
    '(("a" ((call "lookup")) "end") ("b" ((call "lookup")) "end") ("c" ((call "lookup")) "end")
      ("d" ((call "lookup")) "end"))
    '()
    (say engine s "x")
    (offer! engine s (list lookup))
    (say engine s "a")
    (check-equal? '("not-run") (outcomes engine s))
    (check (contains? (caddr (car (results engine s))) "not connected"))
    (check-equal? '("x" (reply "ok x") (tools ("lookup") ()) "a")
      (list-head (shown (car (script-requests script))) 4))
    (connect-client! (engine-presence engine) "c" "1" (notify engine))
    (say engine s "b")
    (offer! engine s '())
    (say engine s "c")
    (check-equal? '("not-run" "done" "not-run") (outcomes engine s))
    (check-equal? 1 (count-of "context-opened" engine s))
    ;; Changed while the model was calling it.
    (offer! engine s (list lookup))
    (say engine s "x")
    (offer! engine s (list (cons '("description" . "other") (remp (lambda (f) (equal? (car f) "description")) lookup))))
    (say engine s "d")
    (check-equal? "done" (car (reverse (outcomes engine s))))))

(test "an error of the engine's own on a session is told, and the user can have it go on"
  (let ([break? #t])
    (parameterize ([console-error-port (open-output-string)])
      (with-script (script engine s) '(("go" ((call "x") (stop length)) "end")) '()
        (connect-client! (engine-presence engine) "c" "1" (lambda (method params) (when break? (error 'test "it broke"))))
        (send! engine s "go")
        (eventually "it is told"
          (lambda () (contains? (or (get (session-state engine s) "reason") "") "Chai failed on this session")))
        (check-equal? "waiting" (get (session-state engine s) "activity"))
        (set! break? #f)
        (continue! engine s)
        (check-equal? 'idle (wait engine s))
        (check-equal? "end" (last-reply engine s))))))

;; No vendor lets the model go on from its own words alone.
(test "after a reply that the user stopped there is nothing to continue, unless it had said nothing"
  (for-each
    (lambda (reply shown?)
      (with-script (script engine s) `(("go" ,reply)) plain
        (send! engine s "go")
        (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
        (pause! 50)
        (cancel-turn! engine s)
        (wait engine s)
        (check-equal? (if shown? 'out-of-date 'continued)
          (call-refused (lambda () (continue! engine s) 'continued)))
        (wait engine s)
        (check-equal? (if shown? 1 2) (count-of "model-started" engine s))
        (say engine s "next")
        (check-equal? "next" (car (reverse (shown (car (script-requests script))))))))
    `(((slowly 1000 5)) ((tries ((think "hm") (do ,(lambda () (pause! 300)))) "whole"))) '(#t #f)))
