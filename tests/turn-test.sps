(import (chezscheme) (test) (support) (scripted) (ai) (agent) (agent plugin) (only (agent system) pause!)
  (only (ai format) request-messages) (only (agent store) save! draft)
  (agent presence) (only (agent client-tools) client-patience) (only (agent engine) agent-store agent-presence))

(define echo
  (make-agent-tool "echo" "Say it back" '()
    (lambda (call) (done (or (call-argument call "text") "nothing")))))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script agent session) lines more body ...)
     (let ([script (make-script lines)])
       (call-with-test-agent (apply scripted-plugins script more)
         (lambda (agent session) body ...)))]))

(define (text-of content) (apply string-append (map text-content content)))

(define plain (list (lambda () (register-tool! echo))))

(test "the calls of a reply run, their results go back, and a reply without calls ends the turn"
  (with-script (script agent s)
    '(("go" ((call "echo" ("text" . "a")) (call "echo" ("text" . "b"))) "done"))
    plain
    (say agent s "go")
    (check-equal? "done" (last-reply agent s))
    (check-equal?
      '("created" "user-message" "settings" "context-opened" "model-started" "message" "tool-result"
        "tool-result" "model-started" "message" "turn-ended")
      (types agent s))
    (check-equal? '("go" (reply "" "echo" "echo") (result "a" #f) (result "b" #f))
      (shown (car (script-requests script))))
    (check-equal? "done" (get (last-body agent s "turn-ended") "reason"))))

(test "vendors repeat their call ids, and ours do not"
  (with-script (script agent s)
    '(("go" ((call "echo" ("text" . "a")) (call "echo" ("text" . "b"))) ((call "echo" ("text" . "c"))) "x"))
    plain
    (say agent s "go")
    (let ([ids (map (lambda (b) (get b "call")) (bodies agent s "tool-result"))])
      (check-equal? 3 (length ids))
      (check (not (member (car ids) (cdr ids))))
      (check (not (equal? (cadr ids) (caddr ids)))))))

(test "a reply cut at the output limit runs none of its calls, and the model is told"
  (with-script (script agent s)
    '(("go" ((call "echo" ("text" . "a")) (stop length)) "smaller"))
    plain
    (say agent s "go")
    (check-equal? '("not-run") (map cadr (results agent s)))
    (check (contains? (caddr (car (results agent s))) "output limit"))
    (check-equal? "smaller" (last-reply agent s))))

(test "a cut reply without calls ends the turn as cut"
  (with-script (script agent s) '(("go" ("half" (stop length)))) '()
    (say agent s "go")
    (check-equal? "cut" (get (last-body agent s "turn-ended") "reason"))
    (say agent s "more")
    (check-equal? "done" (get (last-body agent s "turn-ended") "reason"))))

(test "compacting after a cut reply is not itself cut"
  (with-script (script agent s) '(("one" "first") ("go" ("half" (stop length)))) '()
    (say agent s "one" "go")
    (compact! agent s)
    (wait agent s)
    (check-equal? "done" (get (last-body agent s "turn-ended") "reason"))))

(test "a refusal ends the turn as refused, with the vendor's words"
  (with-script (script agent s) '(("go" ((fail refusal "not that" #f)))) '()
    (say agent s "go")
    (check-equal? '("refused" "not that")
      (let ([b (last-body agent s "turn-ended")]) (list (get b "reason") (get b "message"))))))

(test "an empty reply is asked for again, four times in all"
  (with-script (script agent s) '(("go" ("")) ("again" ((tries ("") "there")))) '()
    (say agent s "go")
    (check-equal? "failed" (get (last-body agent s "turn-ended") "reason"))
    (check-equal? 4 (count-of "model-started" agent s))
    (say agent s "again")
    (check-equal? "there" (last-reply agent s))))

(test "a turn stops after as many replies as the user allows, and can be continued"
  (with-script (script agent s)
    '(("go" ((call "echo")) ((call "echo")) ((call "echo")) ((call "echo")) "end"))
    plain
    (change-settings! agent s '((step-limit . 2)))
    (say agent s "go")
    (check-equal? "step-limit" (get (last-body agent s "turn-ended") "reason"))
    (check-equal? 2 (count-of "message" agent s))
    (check-equal? 2 (count-of "tool-result" agent s))
    (continue! agent s)
    (wait agent s)
    (check-equal? 4 (count-of "message" agent s))
    (change-settings! agent s '((step-limit . #f)))
    (continue! agent s)
    (wait agent s)
    (check-equal? "end" (last-reply agent s))))

(test "a passing failure is tried again, four times in all, and others are not"
  (with-script (script agent s)
    '(("a" ((tries ((fail server "busy" #t)) ((fail server "busy" #t)) ((fail server "busy" #t)) "ok a")))
      ("b" ((fail server "busy" #t)))
      ("c" ((fail authentication "bad key" #f))))
    '()
    (say agent s "a")
    (check-equal? "ok a" (last-reply agent s))
    (check-equal? '(1 2 3 4) (map (lambda (b) (get b "attempt")) (bodies agent s "model-started")))
    (say agent s "b")
    (check-equal? 8 (count-of "model-started" agent s))
    (say agent s "c")
    (check-equal? 9 (count-of "model-started" agent s))
    (check-equal? '("failed" "bad key")
      (let ([b (last-body agent s "turn-ended")]) (list (get b "reason") (get b "message"))))))

(test "a failed turn can be taken up again"
  (with-script (script agent s)
    '(("go" ((tries ((fail authentication "bad key" #f)) "fine")))) '()
    (say agent s "go")
    (check-equal? "failed" (get (last-body agent s "turn-ended") "reason"))
    (continue! agent s)
    (wait agent s)
    (check-equal? "fine" (last-reply agent s))
    (check-equal? 'out-of-date (call-refused (lambda () (continue! agent s))))
    (check-equal? 'out-of-date (call-refused (lambda () (continue! agent s 1))))))

(test "what failed and cut attempts used is counted"
  (with-script (script agent s) '(("a" ((tries ("half" (fail server "busy" #t)) "ok")))) '()
    (say agent s "a")
    (check-equal? '(#(20 2 4 10))
      (map (lambda (e) (vector (get e "uncached") (get e "cache-read") (get e "cache-write") (get e "output")))
           (vector->list (get (session-state agent s) "spent"))))))

(test "a steer joins before the next request, and each follow-up has a turn of its own"
  (let* ([agent-box (box #f)]
         [slow (make-agent-tool "slow" "" '()
                 (lambda (call)
                   (let ([agent (unbox agent-box)])
                     (send! agent "s" "f1")
                     (send! agent "s" "steer" 'steer)
                     (send! agent "s" "f2"))
                   (done "slept")))])
    (with-script (script agent s) '(("go" ((call "slow")) "one"))
      (list (lambda () (register-tool! slow)))
      (set-box! agent-box agent)
      (say agent s "go")
      (check-equal? '(1 1 1 1)
        (map (lambda (b) (vector-length (get b "takes"))) (bodies agent s "model-started")))
      (check-equal? 3 (count-of "turn-ended" agent s))
      (check-equal?
        '("go" (reply "" "slow") (result "slept" #f) "steer" (reply "ok steer") "f1" (reply "ok f1") "f2")
        (shown (car (script-requests script)))))))

(test "a failed turn does not start what waits, and says that it waits"
  (let* ([agent-box (box #f)]
         [script (make-script
                   `(("go" ((do ,(lambda () (send! (unbox agent-box) "s" "next"))) (fail quota "no money" #f)))))])
    (call-with-test-agent (scripted-plugins script)
      (lambda (agent s)
        (set-box! agent-box agent)
        (send! agent s "go")
        (check-equal? 'waiting (wait agent s))
        (check-equal? 1 (count-of "model-started" agent s))
        (check-equal? 1 (vector-length (get (session-state agent s) "queue")))
        ;; Taking it back leaves nothing to wait for.
        (check-equal? '("next") (map text-of (take-back! agent s)))
        (check-equal? 'idle (wait agent s))))))

(test "what waits after a failed turn starts when the user goes on"
  (let* ([agent-box (box #f)]
         [script (make-script
                   `(("go"
                      ((tries ((do ,(lambda () (send! (unbox agent-box) "s" "next"))) (fail quota "no money" #f))
                              "paid")))))])
    (call-with-test-agent (scripted-plugins script)
      (lambda (agent s)
        (set-box! agent-box agent)
        (send! agent s "go")
        (check-equal? 'waiting (wait agent s))
        (continue! agent s)
        (check-equal? 'idle (wait agent s))
        (check-equal? '("go" (reply "paid") "next") (shown (car (script-requests script))))))))

(test "asking again with the same request does nothing, and answers as before"
  (with-script (script agent s) '(("slow" ((slowly 400 5)))) '()
    (check-equal? (send! agent s "a" 'follow-up "r1") (send! agent s "a" 'follow-up "r1"))
    (wait agent s)
    (check-equal? 1 (count-of "user-message" agent s))
    (send! agent s "slow")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state agent s) "reason"))))
    (send! agent s "x")
    (check-equal? 1 (length (take-back! agent s "r2")))
    (send! agent s "y")
    (check-equal? 1 (length (take-back! agent s "r2")))
    (check-equal? 1 (vector-length (get (session-state agent s) "queue")))
    ;; Nothing was there to take, and what comes later stays.
    (take-back! agent s)
    (check-equal? '() (take-back! agent s "r3"))
    (send! agent s "z")
    (check-equal? '() (take-back! agent s "r3"))
    (check-equal? '("z") (map text-of (cancel-turn! agent s 2)))
    (check-equal? '("z") (map text-of (cancel-turn! agent s 2)))
    (wait agent s)
    (check-equal? '("z") (map text-of (cancel-turn! agent s 2)))
    (check-equal? 1 (count-of "cancel" agent s))))

(test "a cancel stops the reply, and the model knows what the user read of it"
  (with-script (script agent s) '(("go" ((slowly 1000 5)))) '()
    (send! agent s "go")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state agent s) "reason"))))
    (pause! 60)
    (cancel-turn! agent s)
    (check-equal? 'idle (wait agent s))
    (check-equal? "cancelled" (get (last-body agent s "turn-ended") "reason"))
    (say agent s "next")
    (check (contains? (cadr (cadr (shown (car (script-requests script))))) "word0"))
    (check-equal? "ok next" (last-reply agent s))))

(test "a cancel while waiting to try again ends the turn"
  (with-script (script agent s) '(("go" ((fail server "busy" #t 30000)))) '()
    (send! agent s "go")
    (eventually "it waits" (lambda () (equal? "retrying" (get (session-state agent s) "reason"))))
    (cancel-turn! agent s)
    (wait agent s)
    (check-equal? "cancelled" (get (last-body agent s "turn-ended") "reason"))))

(test "a cancel before the turn has begun takes the message back"
  (let ([hold #t])
    (with-script (script agent s) '()
      (list
        (lambda ()
          (register-prompt-section! "slow" (lambda (session) (let loop () (when hold (pause! 5) (loop))) #f))))
      (send! agent s "go")
      (check-equal? '("go") (map text-of (cancel-turn! agent s)))
      (set! hold #f)
      (wait agent s)
      (check-equal? 0 (count-of "model-started" agent s)))))

(test "a cancel for a turn that has ended does nothing"
  (with-script (script agent s) '(("b" ((slowly 20 5)))) '()
    (say agent s "a")
    (send! agent s "b")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state agent s) "reason"))))
    (check-equal? '() (cancel-turn! agent s 1))
    (wait agent s)
    (check-equal? "done" (get (last-body agent s "turn-ended") "reason"))))

(test "a message sent after a cancel starts a turn of its own"
  (let ([stubborn (make-agent-tool "stubborn" "" '()
                    (lambda (call) (intend! call '()) (pause! 200) (done "x")) #f #f)])
    (with-script (script agent s) '(("go" ((call "stubborn")))) (list (lambda () (register-tool! stubborn)))
      (send! agent s "go")
      (eventually "it runs" (lambda () (pair? (bodies agent s "tool-started"))))
      (cancel-turn! agent s)
      (send! agent s "next")
      (wait agent s)
      (check-equal? "ok next" (last-reply agent s))
      (check-equal? '("cancelled" "done") (map (lambda (b) (get b "reason")) (bodies agent s "turn-ended"))))))

(test "another model, effort or limit is for the next request"
  (with-script (script agent s) '() '()
    (say agent s "a")
    (change-settings! agent s '((model . "m2") (effort . high) (max-output . 100)))
    (say agent s "b")
    (let ([request (car (script-requests script))])
      (check-equal? '("a" (reply "ok a") (effort high) "b") (shown request))
      (check-equal? "m2" (get (last-body agent s "model-started") "model")))
    ;; A model can be told of another effort, but not of none.
    (change-settings! agent s '((effort . #f)))
    (say agent s "c")
    (check-equal? '("a" (reply "ok a") "b" (reply "ok b") "c") (shown (car (script-requests script))))
    (check-equal? "effort" (get (last-body agent s "context-opened") "why"))))

(test "the vendor's refusal of its own reasoning is remembered"
  (with-script (script agent s)
    '(("a" ((think "hm") "one"))
      ("b" ((tries ((fail vendor-data "thinking does not verify" #f)) "two"))))
    '()
    (say agent s "a" "b" "c")
    (check-equal? "ok c" (last-reply agent s))
    (check-equal? 1 (count-of "vendor-data-cut" agent s))
    (let ([replies (filter reply? (request-messages (car (script-requests script))))])
      (check (not (exists reasoning? (reply-parts (car replies))))))))

(test "a provider that raises, or is not there, fails the turn"
  (with-script (script agent s) '()
    (list (lambda () (register-provider! "broken" (make-provider "broken" (lambda (request) (car 1))))))
    (change-settings! agent s '((provider . "broken")))
    (say agent s "a")
    (check-equal? "failed" (get (last-body agent s "turn-ended") "reason"))
    (change-settings! agent s '((provider . "scripted") (model . #f)))
    (say agent s "b")
    (check-equal? "no model is set" (get (last-body agent s "turn-ended") "message"))))

(test "whenever a message comes, it is answered once or taken back once"
  (random-seed 3)
  (let ([sent '()] [back '()] [quick (tool "quick" (lambda (call) (done "x")))])
    (with-script (script agent s)
      (map (lambda (i) (list (format "m~a" i) '((call "quick")) "end")) (filter even? (iota 200)))
      (list quick)
      (do ([i 0 (+ i 1)]) ((= i 200))
        (let ([text (format "m~a" i)])
          (send! agent s text (if (= 0 (random 2)) 'steer 'follow-up))
          (set! sent (cons text sent))
          (when (= 0 (random 4)) (set! back (append (map text-of (take-back! agent s)) back)))
          (when (= 0 (random 3)) (pause! (random 12)))))
      (wait agent s)
      (let* ([texts (map (lambda (r) (cons (get r "id") (get (vector-ref (get r "body" "parts") 0) "text")))
                         (filter (lambda (r) (equal? (get r "type") "user-message")) (records agent s)))]
             [taken (apply append
                      (map (lambda (b) (map (lambda (id) (cdr (assoc id texts))) (vector->list (get b "takes"))))
                           (bodies agent s "model-started")))])
        (check-equal? (sort string<? sent) (sort string<? (append taken back))))
      ;; The last request shows each that was taken, once and in its place.
      (let ([shown (filter string? (shown (car (script-requests script))))])
        (check-equal? (length shown) (length (remp (lambda (t) (member t back)) sent)))))))

(test "tools that a client brings and takes away are told of from the next request on"
  (define lookup '(("name" . "lookup") ("description" . "") ("parameters" . (("type" . "object"))) ("client" . "c")))
  (define (offer! agent s tools)
    (save! (agent-store agent) s #f
      (list (draft "tools-offered" (list (cons "client" "c") (cons "tools" (list->vector tools)))))))
  (define (notify agent)
    (lambda (method params)
      (when (string=? method "tool-call")
        (return! (agent-presence agent) (get params "session") (get params "call") (done "found")))))
  (client-patience '(50 . 50))
  (with-script (script agent s)
    '(("a" ((call "lookup")) "end") ("b" ((call "lookup")) "end") ("c" ((call "lookup")) "end")
      ("d" ((call "lookup")) "end"))
    '()
    (say agent s "x")
    (offer! agent s (list lookup))
    (say agent s "a")
    (check-equal? '("not-run") (outcomes agent s))
    (check (contains? (caddr (car (results agent s))) "not connected"))
    (check-equal? '("x" (reply "ok x") (tools ("lookup") ()) "a")
      (list-head (shown (car (script-requests script))) 4))
    (connect-client! (agent-presence agent) "c" "1" (notify agent))
    (say agent s "b")
    (offer! agent s '())
    (say agent s "c")
    (check-equal? '("not-run" "done" "not-run") (outcomes agent s))
    (check-equal? 1 (count-of "context-opened" agent s))
    ;; Changed while the model was calling it.
    (offer! agent s (list lookup))
    (say agent s "x")
    (offer! agent s (list (cons '("description" . "other") (remp (lambda (f) (equal? (car f) "description")) lookup))))
    (say agent s "d")
    (check-equal? "done" (car (reverse (outcomes agent s))))))

(test "an error of the agent's own on a session is told, and the user can have it go on"
  (let ([break? #t])
    (parameterize ([console-error-port (open-output-string)])
      (with-script (script agent s) '(("go" ((call "x") (stop length)) "end")) '()
        (connect-client! (agent-presence agent) "c" "1" (lambda (method params) (when break? (car 1))))
        (send! agent s "go")
        (eventually "it is told"
          (lambda () (contains? (or (get (session-state agent s) "reason") "") "the agent failed on this session")))
        (check-equal? "waiting" (get (session-state agent s) "activity"))
        (set! break? #f)
        (continue! agent s)
        (check-equal? 'idle (wait agent s))
        (check-equal? "end" (last-reply agent s))))))

;; No vendor lets the model go on from its own words alone.
(test "after a reply that the user stopped there is nothing to continue, unless it had said nothing"
  (for-each
    (lambda (reply shown?)
      (with-script (script agent s) `(("go" ,reply)) plain
        (send! agent s "go")
        (eventually "it replies" (lambda () (equal? "replying" (get (session-state agent s) "reason"))))
        (pause! 50)
        (cancel-turn! agent s)
        (wait agent s)
        (check-equal? (if shown? 'out-of-date 'continued)
          (call-refused (lambda () (continue! agent s) 'continued)))
        (wait agent s)
        (check-equal? (if shown? 1 2) (count-of "model-started" agent s))
        (say agent s "next")
        (check-equal? "next" (car (reverse (shown (car (script-requests script))))))))
    `(((slowly 1000 5)) ((tries ((think "hm") (do ,(lambda () (pause! 300)))) "whole"))) '(#t #f)))
