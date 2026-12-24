(import (chezscheme) (test) (support) (scripted) (ai) (chai engine) (chai plugin)
  (only (ai format) request-messages) (only (chai engine system) pause! path-join monotonic-milliseconds)
  (only (chai engine core) state-of engine-store) (only (chai engine store) with-store) (only (chai engine apart) run-apart ending-how)
  (only (chai engine state) state-calls call-state-status) (chai engine calls))

(define echo (tool "echo" (lambda (call) (done (or (call-argument call "text") "nothing")))))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script engine session) lines (add ...) body ...)
     (let ([script (make-script lines)])
       (call-with-test-engine (scripted-plugins script add ...)
         (lambda (engine session) body ...)))]))

(define (sorted-outcomes engine s) (sort string<? (outcomes engine s)))
(define (last-parts engine s) (get (last-body engine s "tool-result") "parts"))
(define (file-of engine-folder name) (path-join engine-folder "files" name))

(test "calls run at the same time, and their results go back in the order of the calls"
  (define-gate open! wait-at)
  (with-script (script engine s) '(("go" ((call "first") (call "second")) "end"))
    ((tool "first" (lambda (call) (wait-at) (done "1")))
     (tool "second" (lambda (call) (open!) (done "2"))))
    (send! engine s "go")
    (wait engine s)
    (check-equal? '("go" (reply "" "first" "second") (result "1" #f) (result "2" #f))
      (list-sort
        (lambda (a b) (and (pair? a) (pair? b) (eq? (car a) 'result) (eq? (car b) 'result) (string<? (cadr a) (cadr b))))
        (shown (car (script-requests script)))))))

(test "a call of no tool, or with arguments that are no object, does not run"
  (with-script (script engine s)
    '(("go" ((call "none") (raw-call "echo" "[1") (raw-call "echo" "")) "end")) (echo)
    (say engine s "go")
    (check-equal? '("done" "not-run" "not-run") (sorted-outcomes engine s))
    (check (exists (lambda (r) (contains? (caddr r) "no tool named \"none\"")) (results engine s)))))

(test "a tool that raises, gives nonsense or leaves gives a failed result, and the others go on"
  (with-script (script engine s)
    '(("go" ((call "raises") (call "nonsense") (call "leaves") (call "echo")) "end"))
    (echo (tool "raises" (lambda (call) (error 'raises "went wrong")))
      (tool "nonsense" (lambda (call) 'yes)) (tool "leaves" (lambda (call) (exit 1))))
    (say engine s "go")
    (check-equal? '("done" "failed" "failed" "failed") (sorted-outcomes engine s))
    (check-equal? "end" (last-reply engine s))))

(define (string-search text part)
  (let loop ([i 0])
    (if (string=? (substring text i (+ i (string-length part))) part) i (loop (+ i 1)))))

(test "a long result is shown by its head and tail, cut between lines, and kept whole"
  (let ([text (apply string-append (map (lambda (i) (format "line ~a é\n" i)) (iota 20000)))])
    (with-script (script engine s) '(("go" ((call "long")) "end"))
      ((tool "long" (lambda (call) (done text))))
      (say engine s "go")
      (let* ([part (vector-ref (last-parts engine s) 0)] [shown (get part "text")])
        (check (< (string-length shown) 42000))
        (check (contains? shown "line 0 é\nline 1 é\n"))
        (check (contains? shown "line 19999 é\n"))
        (check (contains? shown " é\n\n["))
        (let ([path (let* ([from (string-search shown "whole is in ")] [to (string-search shown "]\nline")])
                      (substring shown (+ from 12) to))])
          (check-equal? (get part "file") (path-last path))
          (check-equal? text (call-with-input-file path get-string-all)))))))

(test "a result can hold images, and details that only clients see"
  (with-script (script engine s) '(("go" ((call "look")) "end"))
    ((tool "look"
       (lambda (call)
         (done (list (make-text "here") (make-image "image/png" (tiny-png 7))) '(("path" . "x.png"))))))
    (say engine s "go")
    (let ([request (car (script-requests script))])
      (check-equal? '(result "here<image>" #f) (caddr (shown request)))
      (check-equal? (image-base64 (make-image "image/png" (tiny-png 7)))
        (image-base64 (cadr (tool-result-parts (caddr (request-messages request)))))))
    (check-equal? '(("path" . "x.png")) (get (last-body engine s "tool-result") "details"))
    (check (not (get (vector-ref (last-parts engine s) 1) "data")))))

(test "edits under one lock follow one another, whatever session they are of"
  (let ([inside 0] [most 0] [mutex (make-mutex)])
    (define (locked call)
      (call-lock! call "file")
      (with-mutex mutex (set! inside (+ inside 1)) (set! most (max most inside)))
      (pause! 5)
      (with-mutex mutex (set! inside (- inside 1)))
      (done "x"))
    (with-script (script engine s) '(("go" ((call "locked") (call "locked") (call "locked")) "end"))
      ((tool "locked" locked))
      (let ([other (create-session! engine (current-directory))])
        (send! engine s "go")
        (send! engine other "go")
        (wait engine s)
        (wait engine other)
        (check-equal? 1 most)
        (check-equal? '("done" "done" "done") (outcomes engine other))))))

(test "the hooks before a tool allow, deny or ask, and a hook that goes wrong denies"
    (with-script (script engine s)
      '(("go"
          ((call "echo" ("how" . "raise")) (call "echo" ("how" . "loop")) (call "echo" ("how" . "leave"))
           (call "echo" ("how" . "nonsense")) (call "echo" ("how" . "deny")) (call "echo" ("text" . "ran")))
          "end"))
      (echo
       (hook 'call "guard"
         (lambda (call judged)
           (case (call-argument call "how")
             [("raise") (error 'test "it broke")]
             [("loop") (let loop () (loop))]
             [("leave") (exit 0)]
             [("nonsense") 'yes]
             [("deny") (deny "Not today.")]
             [else allow])) 0.3))
      (say engine s "go")
      (check-equal? '("denied" "denied" "denied" "denied" "denied" "done") (sorted-outcomes engine s))
      (check (exists (lambda (r) (string=? (caddr r) "Not today.")) (results engine s)))))

(define (asking) (hook 'call "asks" (lambda (call judged) (ask "May it?"))))
(define (requests engine s) (vector->list (get (session-state engine s) "requests")))
(define (request-for engine s place)
  (let ([suffix (format "_~a" place)])
    (get (find (lambda (r) (contains? (get r "call") suffix)) (requests engine s)) "id")))

(test "an approval is asked for, the first answer holds, and a refusal carries the user's words"
  (with-script (script engine s)
    '(("go" ((call "echo" ("text" . "yes")) (call "echo") (call "echo")) "end")) (echo (asking))
    (send! engine s "go")
    (eventually "all ask" (lambda () (= 3 (length (requests engine s)))))
    (check-equal? 'waiting (wait engine s))
    (let ([one (request-for engine s 1)] [two (request-for engine s 2)] [three (request-for engine s 3)])
      (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s one "maybe"))))
      (answer! engine s one 'allow)
      (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s one 'deny))))
      (answer! engine s two 'deny '((words . "Use the other one.")))
      (answer! engine s three 'deny))
    (wait engine s)
    (check-equal? '("denied" "denied" "done") (sorted-outcomes engine s))
    (check (exists (lambda (r) (contains? (caddr r) "They said: Use the other one.")) (results engine s)))))

(test "a cancel ends what waits for an answer, and a late answer has no effect"
  (with-script (script engine s) '(("go" ((call "echo")) "end")) (echo (asking))
    (send! engine s "go")
    (wait engine s)
    (let ([id (request-for engine s 1)])
      (cancel-turn! engine s)
      (wait engine s)
      (check-equal? '("cancelled") (outcomes engine s))
      (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s id 'allow)))))))

(test "without a user, approvals are refused and questions fail"
  (with-script (script engine s) '(("go" ((call "echo") (call "asker")) "end"))
    (echo (tool "asker" (lambda (call) (done (ask-user! call "Which?"))))
      (hook 'call "asks" (lambda (call judged) (if (string=? (call-name call) "echo") (ask "May it?") #f))))
    (change-settings! engine s '((unattended . #t)))
    (say engine s "go")
    (check-equal? '("denied" "failed") (sorted-outcomes engine s))))

(test "a tool can ask the user, more than once"
  (with-script (script engine s) '(("go" ((call "asker")) "end"))
    ((tool "asker"
       (lambda (call)
         (let* ([a (ask-user! call "First?")] [b (ask-user! call "Second?")]) (done (string-append a b))))))
    (send! engine s "go")
    (for-each
      (lambda (question answer)
        (eventually "it asks"
          (lambda () (exists (lambda (r) (equal? question (question-of r))) (requests engine s))))
        (answer! engine s (get (car (requests engine s)) "id") answer))
      '("First?" "Second?") '("a" "b"))
    (wait engine s)
    (check-equal? "ab" (caddr (car (results engine s))))))

(test "a hook after a tool changes what the model reads, and one that raises withholds it"
  (with-script (script engine s)
    '(("go" ((call "echo" ("text" . "secret")) (call "echo" ("text" . "fine"))) "end"))
    (echo
     (hook 'result "after"
       (lambda (call outcome)
         (if (string=? (outcome-text outcome) "secret") (error 'test "it broke") (done (string-append "seen: " (outcome-text outcome)))))))
    (say engine s "go")
    (check-equal? '("done" "done") (outcomes engine s))
    (check (exists (lambda (r) (string=? (caddr r) "seen: fine")) (results engine s)))
    (check (not (exists (lambda (r) (contains? (caddr r) "secret")) (results engine s))))
    (check (exists (lambda (r) (contains? (caddr r) "withheld")) (results engine s)))))

(test "what a hook says before a request is told to the model, and one that goes wrong fails the turn"
  (let ([say-what "It is Monday."])
    (with-script (script engine s) '()
      ((hook 'request "day"
         (lambda (session)
           (cond
             [(eq? say-what 'raise) (error 'test "it broke")]
             [(branch-data session "told") #f]
             [else (save-branch-data! session "told" #t) say-what]))))
      (say engine s "a" "b")
      (check-equal? '((told "It is Monday.") "a" (reply "ok a") "b") (shown (car (script-requests script))))
      (set! say-what 'raise)
      (say engine s "c")
      (check-equal? "failed" (get (last-body engine s "turn-ended") "reason"))
      (check (contains? (get (last-body engine s "turn-ended") "message") "\"day\"")))))

(test "a listener hears of a turn's end once, and one that raises harms nothing"
  (let ([ends '()] [log (open-output-string)])
    (parameterize ([console-error-port log])
      (with-script (script engine s) '()
        ((listener 'turn-ended "bad" (lambda (session ended) (error 'test "it broke")))
         (listener 'turn-ended "good"
           (lambda (session ended) (set! ends (cons (cons (session-id session) (get ended "reason")) ends)))))
        (say engine s "a")
        (eventually "it hears" (lambda () (pair? ends)))
        (check-equal? '(("s" . "done")) ends)))
    (check (contains? (get-output-string log) "the hook \"bad\" raised"))))

(test "a cancel ends a tool, and one that does not listen is left behind"
  (define-gate open! wait-at)
  (with-script (script engine s) '(("go" ((call "listens") (call "deaf") (call "waits")) "end"))
    ((tool "listens"
       (lambda (call)
         (intend! call '())
         (let loop () (unless (call-cancelled? call) (pause! 2) (loop)))
         (failed "stopped")))
     (tool "deaf" (lambda (call) (intend! call '()) (wait-at) (done "too late")) #f (lambda (call data) (void)))
     (tool "waits" (lambda (call) (done (ask-user! call "?")))))
    (send! engine s "go")
    (eventually "they run"
      (lambda () (and (= 2 (length (bodies engine s "tool-started"))) (pair? (requests engine s)))))
    (cancel-turn! engine s)
    (check-equal? 'idle (wait engine s))
    (check-equal? '("cancelled" "cancelled" "cancelled") (outcomes engine s))
    (check-equal? "cancelled" (get (last-body engine s "turn-ended") "reason"))
    (open!)
    (say engine s "next")
    (check-equal? "ok next" (last-reply engine s))
    (check-equal? 3 (count-of "tool-result" engine s))))

(test "a call knows its session's folder and keeps a folder of its own while it runs"
  (let ([kept #f])
    (with-script (script engine s) '(("go" ((call "keeps")) "end"))
      ((tool "keeps"
         (lambda (call)
           (set! kept (call-work-folder call))
           (check (file-directory? kept))
           (done (call-folder call)))))
      (say engine s "go")
      (check (file-directory? (caddr (car (results engine s)))))
      (check (not (file-exists? kept))))))

(test "a folder that has gone is said to be gone"
  (with-script (script engine s) '(("go" ((call "echo")) "end")) (echo)
    (delete-directory (get (last-body engine s "created") "folder"))
    (say engine s "go")
    (check-equal? '("not-run") (outcomes engine s))
    (check (contains? (caddr (car (results engine s))) "is not there"))))

(test "an outcome that nobody knows stops the session until the user has seen it"
  (with-script (script engine s) '(("go" ((call "lost")) "end"))
    ((tool "lost" (lambda (call) (intend! call '()) (error 'test "it broke"))))
    (send! engine s "go")
    (check-equal? 'waiting (wait engine s))
    (check-equal? '("unknown") (outcomes engine s))
    (check-equal? 1 (count-of "model-started" engine s))
    (continue! engine s)
    (check-equal? 'idle (wait engine s))
    (check-equal? "end" (last-reply engine s))
    (change-settings! engine s '((unattended . #t)))
    (say engine s "go")
    (check-equal? "failed" (get (last-body engine s "turn-ended") "reason"))))

(test "a tool that raises after it began is asked what became of it"
  (with-script (script engine s) '(("go" ((call "settles")) "end"))
    ((tool "settles" (lambda (call) (intend! call '(("n" . 1))) (error 'test "it broke"))
       (lambda (call data) (done (format "settled ~a" (get data "n"))))))
    (say engine s "go")
    (check-equal? '(("settles" "done" "settled 1")) (results engine s))))

;; The session's thread can have read its state just before a call ended.
(test "a call that has its result is neither asked what became of it nor told to end"
  (let ([asked '()] [earlier #f] [engine-of #f])
    (define (note what) (lambda (call data) (set! asked (cons what asked)) (done "again")))
    (with-script (script engine s) '(("go" ((call "quick")) "end"))
      ((tool "quick"
         (lambda (call)
           (intend! call '())
           (set! earlier (state-of engine-of "s"))
           (done "once"))
         (note 'settled) (note 'cancelled)))
      (set! engine-of engine)
      (say engine s "go")
      (let ([c (car (state-calls earlier))])
        (check-equal? 'started (call-state-status c))
        (start-call! engine s earlier c 'settle)
        (cancel-call! engine s c)
        (pause! 100)
        (check-equal? '() asked)
        (check-equal? '("done") (outcomes engine s))))))

(test "live output is shown until the result is saved"
  (define-gate open! wait-at)
  (let ([seen '()] [mutex (make-mutex)])
    (with-script (script engine s) '(("go" ((call "talks")) "end"))
      ((tool "talks" (lambda (call) (call-progress! call "half ") (call-progress! call "way") (wait-at) (done "all"))))
      (let ([stop! (watch-session engine s
                     (lambda (kind value) (when (eq? kind 'live) (with-mutex mutex (set! seen (cons value seen))))))])
        (send! engine s "go")
        (eventually "it is seen"
          (lambda ()
            (with-mutex mutex
              (contains? (apply string-append (map (lambda (l) (get l "text")) (reverse seen))) "half way"))))
        (open!)
        (wait engine s)
        (stop!)))))

(define (waiting-for engine s) (get (session-state engine s) "reason"))

(test "a call whose thread fails is not run again until the user says so"
  (let ([runs 0] [log (open-output-string)])
    (define (spoilt content)
      (let ([outcome (done content)])
        (set-car! content 5)
        outcome))
    (parameterize ([console-error-port log])
      (with-script (script engine s) '(("go" ((call "acts")) "end"))
        ((tool "acts" (lambda (call) (set! runs (+ runs 1)) (spoilt (list (make-text "acted"))))))
        (send! engine s "go")
        (check-equal? 'waiting (wait engine s))
        (check (contains? (waiting-for engine s) "Chai failed on this session: "))
        (pause! 100)
        (check-equal? 1 runs)
        (check (< (string-length (get-output-string log)) 500))
        (cancel-turn! engine s)
        (check-equal? 'idle (wait engine s))
        (check-equal? '("cancelled") (outcomes engine s))
        (say engine s "next")
        (check-equal? "ok next" (last-reply engine s))))))

(define (spin ms)
  (let ([end (+ (monotonic-milliseconds) ms)]) (let loop () (when (< (monotonic-milliseconds) end) (loop)))))

(test "what takes too long is not ended in the middle of a change to what Chai keeps"
  (with-script (script engine s) '() ()
    (let ([changed #f] [went-on #f])
      (check-equal? 'left
        (ending-how
          (run-apart 20 (lambda () #f)
            (lambda ()
              (with-store (engine-store engine) (spin 300) (set! changed #t))
              (spin 1000)
              (set! went-on #t)))))
      (check (not changed))
      (eventually "the change is whole" (lambda () changed))
      (pause! 1200)
      (check (not went-on)))))

(test "an answer that a plugin gives first, as it heard of it, is no failure of the user's, unless it is another"
  (with-script (script engine s) '()
    ((hook 'answer "first"
       (lambda (session request answer)
         (when (equal? (get answer "origin" "kind") "user") (answer-approval! session (get request "id") 'allow))
         #f)))
    (let ([ask-now! (lambda () (ask! (view engine s) (ask "May I?")))])
      (answer! engine s (ask-now!) 'allow)
      (check-equal? 1 (count-of "answer" engine s))
      (check-equal? 'out-of-date (let ([id (ask-now!)]) (call-refused (lambda () (answer! engine s id 'deny))))))))

(test "what was left behind and then fails by itself ends quietly, whenever it is looked at"
  (define mutex (make-mutex))
  (define left? #f)
  (define failed 0)
  (define lost '())
  (define (fail-after ticks)
    (lambda ()
      (base-exception-handler
        (lambda (c) (with-mutex mutex (set! lost (cons ticks lost))) (let wait () (pause! 1000) (wait))))
      (set-timer 0)
      (let wait () (unless left? (pause! 1) (wait)))
      (with-mutex mutex (set! failed (+ failed 1)))
      (set-timer ticks)
      (error 'fail-after "it failed")))
  (do ([ticks 1 (+ ticks 1)]) ((> ticks 300))
    (check-equal? 'left (ending-how (run-apart 60000 (lambda () #t) (fail-after ticks)))))
  (set! left? #t)
  (eventually "all have failed" (lambda () (= failed 300)))
  (pause! 50)
  (check-equal? '() lost))
