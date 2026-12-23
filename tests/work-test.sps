;;; Work that goes on after its call has a result, and what is hidden.
(import (chezscheme) (test) (support) (scripted) (json) (ai) (chai engine) (chai plugin)
  (only (ai format) request-messages) (only (chai engine system) pause! path-join) (only (chai engine core) engine-store)
  (only (chai engine store) save! draft) (only (chai engine json) object field))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script engine session) lines (add ...) body ...)
     (let ([script (make-script lines)])
       (call-with-test-engine (scripted-plugins script add ...)
         (lambda (engine session) body ...)))]))

(define (parts text) (vector (object (field "type" "text") (field "text" text))))
(define (record! engine s type . fields)
  (save! (engine-store engine) s #f (list (draft type (apply append fields)))))

;; What each command that the tests let end gives, by its text; and those that
;; were told to stop.
(define ends (make-hashtable string-hash string=?))
(define stops '())
(define mutex (make-mutex))
(define (end! text outcome) (with-mutex mutex (hashtable-set! ends text outcome)))
(define (forget!)
  (with-mutex mutex
    (hashtable-clear! ends)
    (set! stops '())))

(define (run call)
  (define text (call-argument call "text"))
  (let loop ()
    (cond
      [(with-mutex mutex (hashtable-ref ends text #f)) => values]
      [(call-cancelled? call) (failed "stopped")]
      [else (pause! 3) (loop)])))
(define bash
  (tool "bash"
    (lambda (call)
      (when (call-argument call "lock") (call-lock! call "file"))
      (call-lock! call (call-argument call "text"))
      (intend! call '(("x" . 1)))
      (call-progress! call "so far")
      (when (call-argument call "background") (check (call-background! call)) (check (call-in-background? call)))
      (run call))
    (lambda (call data) (check-equal? '(("x" . 1)) data) (run call))
    (lambda (call data) (with-mutex mutex (set! stops (cons (call-argument call "text") stops))))))

(define (goes-on engine s) (map (lambda (w) (get w "work")) (vector->list (get (session-state engine s) "work"))))
(define (last-shown script) (shown (car (script-requests script))))
(define news "[bash-1 has ended: done]\nbuilt")
(define (ended? engine s) (null? (goes-on engine s)))
(define (work-ends! engine s text outcome)
  (define before (length (goes-on engine s)))
  (end! text outcome)
  (eventually "the work ends" (lambda () (< (length (goes-on engine s)) before))))
(define (notices engine s) (map (lambda (b) (get b "text")) (bodies engine s "notice")))

(define (background-call text) `((call "bash" ("text" . ,text) ("background" . #t))))
(define lines
  `(("go" ,(background-call "a") "started") ("more" ,(background-call "b") "also") ("third" ,(background-call "c") "also") ("fourth" ,(background-call "d") "also")
    ("wait" ((call "bash" ("text" . "a"))) "waited") ("slow" ((slowly 1000 5)))))
(define-syntax with-work
  (syntax-rules ()
    [(_ (script engine s) body ...)
     (with-script (script engine s) lines (bash)
       (forget!)
       (say engine s "go")
       body ...)]))

(test "a turn ends though work goes on, and the end of that starts one, told once"
  (with-work (script engine s)
    (check-equal? "idle" (get (session-state engine s) "activity"))
    (check-equal? '("bash-1") (goes-on engine s))
    (check-equal? 1 (get (car (list-sessions engine)) "work"))
    (check-equal? '#("bash-1") (get (last-body engine s "turn-ended") "running"))
    (check-equal? '(result "It goes on in the background as bash-1. You will be told when it ends." #f) (caddr (last-shown script)))
    (check-equal? '("so far" 0 #t) (call-with-values (lambda () (read-work engine s "bash-1")) list))
    (check-equal? '("far" 3 #t) (call-with-values (lambda () (read-work engine s "bash-1" 3)) list))
    (work-ends! engine s "a" (done "built"))
    (wait engine s)
    (check-equal? `((reply "started") ,news) (list-tail (last-shown script) 3))
    (check-equal? '("built" 0 #f) (call-with-values (lambda () (read-work engine s "bash-1")) list))
    (check-equal? #f (get (car (list-sessions engine)) "work"))
    (say engine s "next")
    (check-equal? 1 (length (filter (lambda (m) (equal? m news)) (last-shown script))))
    (check-equal? 'out-of-date (call-refused (lambda () (read-work engine s "bash-2"))))))

(test "after a cancel the end of work waits for the next message, and is not taken back"
  (with-work (script engine s)
    (send! engine s "slow")
    (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
    (work-ends! engine s "a" (done "built"))
    (check-equal? '() (cancel-turn! engine s))
    (check-equal? 'idle (wait engine s))
    (check-equal? 0 (count-of "work-told" engine s))
    (say engine s "next")
    (check-equal? `(,news "next") (list-tail (last-shown script) 6))))

(test "each branch that shows the start is told the end once, and for the others the user is told"
  (with-work (script engine s)
    (let ([started (get (record-of engine s "message") "id")])
      (move! engine s (said-id engine s "go"))
      (say engine s "elsewhere")
      (work-ends! engine s "a" (done "built"))
      (pause! 50)
      (check-equal? 'idle (wait engine s))
      (check-equal? 0 (count-of "work-told" engine s))
      (check-equal? '("bash-1, which was started on another branch, has ended: done.") (notices engine s))
      ;; To go back is not to say something.
      (move! engine s started)
      (check-equal? 'idle (wait engine s))
      (check-equal? 0 (count-of "work-told" engine s))
      (say engine s "and now")
      (check (member news (last-shown script)))
      (move! engine s started)
      (say engine s "again")
      (check (member news (last-shown script)))
      (check-equal? 2 (count-of "work-told" engine s)))))

(test "an end that comes after a move back does not go on with what the user left, before he says something"
  (with-script (script engine s) `(("go" ,(background-call "a") ((call "echo")) "end")) (bash (tool "echo" (lambda (call) (done "x"))))
    (forget!)
    (say engine s "go")
    (move! engine s (get (record-of engine s "tool-result" 0) "id"))
    (work-ends! engine s "a" (done "built"))
    (check-equal? 'idle (wait engine s))
    (check-equal? '(3 2) (list (count-of "message" engine s) (length (results engine s))))
    (say engine s "else")
    (check-equal? `(,news "else") (list-tail (last-shown script) 3))))

(define (says-that-it-runs? script name)
  (exists (lambda (m) (and (pair? m) (eq? (car m) 'told) (contains? (cadr m) name))) (last-shown script)))

(test "a fork and a new context say what runs, and only the session that started it hears of its end"
  (with-work (script engine s)
    (let-values ([(fork messages) (fork-session! engine s)])
      (check-equal? '() (goes-on engine fork))
      (check (contains? (get (last-body engine fork "forked") "told") "bash-1 (bash)"))
      (work-ends! engine s "a" (done "built"))
      (wait engine s)
      (say engine fork "x")
      (check (not (member news (last-shown script)))))
    (say engine s "more")
    ;; A copy that shows bash-2 alone gives its own work another name.
    (move! engine s (said-id engine s "go"))
    (say engine s "third")
    (let-values ([(fork messages) (fork-session! engine s)])
      (say engine fork "fourth")
      (check-equal? '("bash-4") (goes-on engine fork))
      (delete-session! engine fork))
    (reload! engine s)
    (wait engine s)
    (say engine s "x")
    (check (says-that-it-runs? script "bash-3 (bash)"))
    ;; A branch that will not be told of its end is not told that it runs.
    (move! engine s (said-id engine s "go"))
    (say engine s "x")
    (check (not (says-that-it-runs? script "bash-")))))

(test "work keeps its locks and its folder, and is gone on with when the engine is opened again"
  (let ([folder (new-folder)] [script (make-script lines)])
    (forget!)
    (call-with-engine folder (scripted-plugins script bash)
      (lambda (engine)
        (create-session! engine folder '() "s")
        (create-session! engine folder '() "t")
        (say engine "s" "go")
        (send! engine "t" "wait")
        (pause! 50)))
    (wait-for-folder folder)
    (call-with-engine folder (scripted-plugins script bash)
      (lambda (engine)
        (check-equal? '("bash-1") (goes-on engine "s"))
        (pause! 100)
        (check-equal? 0 (count-of "tool-started" engine "t"))
        (work-ends! engine "s" "a" (done "built"))
        (check-equal? 'idle (wait engine "s"))
        (check (exists (lambda (request) (member news (shown request))) (script-requests script)))
        (check-equal? 'idle (wait engine "t"))
        (check-equal? '(("bash" "done" "built")) (results engine "t"))))
    (remove-folder folder)))

(test "the user sends a call to the background, but only one that has begun"
  (with-script (script engine s) lines (bash (tool "ask" (lambda (call) (done (ask-user! call "?"))) #f #f '(needs-user)))
    (forget!)
    (send! engine s "wait")
    (eventually "it runs" (lambda () (equal? '("started") (map (lambda (c) (get c "status")) (vector->list (get (session-state engine s) "calls"))))))
    (let ([call (get (last-body engine s "tool-started") "call")])
      (check-equal? 'out-of-date (call-refused (lambda () (send-to-background! engine s "c1"))))
      (check-equal? "bash-1" (send-to-background! engine s call))
      (check-equal? "bash-1" (send-to-background! engine s call))
      (check-equal? 'idle (wait engine s))
      (check (contains? (cadr (list-ref (last-shown script) 2)) "The user sent this to the background. It goes on"))
      (work-ends! engine s "a" (done "built"))
      (check-equal? 'out-of-date (call-refused (lambda () (send-to-background! engine s call)))))))

(test "work that is stopped starts no turn, and is told with the next message"
  (with-work (script engine s)
    (say engine s "more")
    (check-equal? 'out-of-date (call-refused (lambda () (end-work! engine s "bash-3"))))
    (end-work! engine s "bash-2")
    (check-equal? '("b") stops)
    (eventually "it ends" (lambda () (equal? '("bash-1") (goes-on engine s))))
    (check-equal? "cancelled" (get (last-body engine s "work-ended") "outcome"))
    (end-work! engine s)
    (eventually "all ends" (lambda () (ended? engine s)))
    (check-equal? 'idle (wait engine s))
    (check-equal? 0 (count-of "work-told" engine s))
    (say engine s "x")
    (check-equal? '("[bash-2 has ended: cancelled]\nstopped" "[bash-1 has ended: cancelled]\nstopped" "x")
      (list-tail (last-shown script) 8))))

(test "a tool that does not end when it is told to loses its work, and nothing waits for it"
  (with-script (script engine s) '(("go" ((call "deaf")) "started"))
    ((tool "deaf" (lambda (call) (intend! call '()) (call-background! call) (let loop ([n 0]) (when (< n 2400) (pause! 5) (loop (+ n 1)))) (done "late"))))
    (say engine s "go")
    (end-work! engine s "deaf-1")
    (eventually "it is given up" (lambda () (ended? engine s)))
    (check (contains? (get (vector-ref (get (last-body engine s "work-ended") "parts") 0) "text") "may still be running"))))

(test "an end that is not known starts no turn, and the user is told"
  (with-work (script engine s)
    (work-ends! engine s "a" (unknown "Who knows."))
    (check-equal? 'idle (wait engine s))
    (check-equal? '("It is not known what became of bash-1.") (notices engine s))
    (check-equal? 0 (count-of "work-told" engine s))
    (say engine s "x")
    (check (member "[bash-1 has ended: unknown]\nWho knows." (last-shown script)))))

(test "a session that is deleted takes its work with it"
  (with-work (script engine s)
    (delete-session! engine s)
    (check-equal? '("a") stops)
    (check-equal? '() (list-sessions engine))))

(test "a hook has its say on what work gives, and a tool cannot go on before it said what it does"
  (with-script (script engine s) lines
    ((tool "bash" (lambda (call) (check-equal? #f (call-background! call)) (intend! call '()) (call-background! call) (done "secret")))
     (hook 'result "hides" (lambda (call outcome) (done "hidden"))))
    (say engine s "go")
    (eventually "it ends" (lambda () (ended? engine s)))
    (wait engine s)
    (check (member "[bash-1 has ended: done]\nhidden" (last-shown script)))))

;;; ---------------------------------------------------------------- hidden

(define echo (tool "echo" (lambda (call) (done "secret"))))
(define (hidden-lines) '(("one" ((call "echo")) "first") ("two" "second")))

(test "what is hidden is left out from there on, in a context of its own, and elsewhere it stays"
  (with-script (script engine s) (hidden-lines) (echo)
    (say engine s "one" "two")
    (let ([here (get (session-state engine s) "end")] [replies (map (lambda (r) (get r "id")) (filter (lambda (r) (equal? (get r "type") "message")) (records engine s)))])
      (hide! engine s (list (car replies) (said-id engine s "two")))
      (say engine s "three")
      (check-equal? '("one" (reply "first") "What was said here was removed by the user." (reply "second") "three") (last-shown script))
      (check-equal? '("start" "hidden") (map (lambda (b) (get b "why")) (bodies engine s "context-opened")))
      (move! engine s here)
      (say engine s "four")
      (check-equal? '("one" (reply "" "echo") (result "secret" #f) (reply "first") "two" (reply "second"))
        (list-head (last-shown script) 6))
      (check-equal? 'out-of-date (call-refused (lambda () (hide! engine s '("none"))))))))

(test "where a hidden message leaves two replies in a row, or one at the beginning, something stands in its place"
  (with-script (script engine s) '() ()
    (say engine s "one" "two")
    (hide! engine s (list (said-id engine s "one") (said-id engine s "two")))
    (say engine s "x")
    (let ([removed "What was said here was removed by the user."])
      (check-equal? `(,removed (reply "ok one") ,removed (reply "ok two") "x") (last-shown script)))))

(test "a result that is hidden alone says so"
  (with-script (script engine s) (hidden-lines) (echo)
    (say engine s "one")
    (hide! engine s (list (get (record-of engine s "tool-result") "id")))
    (say engine s "x")
    (check-equal? '("one" (reply "" "echo") (result "This was removed by the user." #f) (reply "first") "x")
      (last-shown script))))

(test "a command of the user's is shown with the next request, on its branch, or not at all"
  (with-script (script engine s) '() ()
    (say engine s "one")
    (record! engine s "user-command" (field "command" "ls") (field "parts" (parts "$ ls\na.txt")) (field "status" 0) (field "shown" #t))
    (record! engine s "user-command" (field "command" "pwd") (field "parts" (parts "$ pwd")) (field "status" 0))
    (check-equal? '("stop" "ignore")
      (map (lambda (r) (get r "unknown")) (filter (lambda (r) (equal? (get r "type") "user-command")) (records engine s))))
    (check-equal? 'idle (wait engine s))
    (say engine s "two")
    (check-equal? '("one" (reply "ok one") "$ ls\na.txt" "two") (last-shown script))
    (say engine s "three")
    (check-equal? '("$ ls\na.txt" "two" (reply "ok two") "three") (list-tail (last-shown script) 2))))
