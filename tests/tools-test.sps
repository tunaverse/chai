(import (chezscheme) (test) (support) (scripted) (ai) (agent) (agent plugin)
  (only (ai format) request-messages) (only (agent system) pause! path-join monotonic-milliseconds)
  (only (agent engine) hook-limit state-of agent-store) (only (agent store) with-store) (only (agent apart) run-apart)
  (only (agent state) state-calls call-state-status) (agent calls))

(define echo (tool "echo" (lambda (call) (done (or (call-argument call "text") "nothing")))))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script agent session) lines (add ...) body ...)
     (let ([script (make-script lines)])
       (call-with-test-agent (scripted-plugins script add ...)
         (lambda (agent session) body ...)))]))

(define (sorted-outcomes agent s) (sort string<? (outcomes agent s)))
(define (last-parts agent s) (get (last-body agent s "tool-result") "parts"))
(define (file-of agent-folder name) (path-join agent-folder "files" name))

(test "calls run at the same time, and their results go back in the order of the calls"
  (define-gate open! wait-at)
  (with-script (script agent s) '(("go" ((call "first") (call "second")) "end"))
    ((tool "first" (lambda (call) (wait-at) (done "1")))
     (tool "second" (lambda (call) (open!) (done "2"))))
    (send! agent s "go")
    (wait agent s)
    (check-equal? '("go" (reply "" "first" "second") (result "1" #f) (result "2" #f))
      (list-sort
        (lambda (a b) (and (pair? a) (pair? b) (eq? (car a) 'result) (eq? (car b) 'result) (string<? (cadr a) (cadr b))))
        (shown (car (script-requests script)))))))

(test "a call of no tool, or with arguments that are no object, does not run"
  (with-script (script agent s)
    '(("go" ((call "none") (raw-call "echo" "[1") (raw-call "echo" "")) "end")) (echo)
    (say agent s "go")
    (check-equal? '("done" "not-run" "not-run") (sorted-outcomes agent s))
    (check (exists (lambda (r) (contains? (caddr r) "no tool named \"none\"")) (results agent s)))))

(test "a tool that raises, gives nonsense or leaves gives a failed result, and the others go on"
  (with-script (script agent s)
    '(("go" ((call "raises") (call "nonsense") (call "leaves") (call "echo")) "end"))
    (echo (tool "raises" (lambda (call) (error 'raises "went wrong")))
      (tool "nonsense" (lambda (call) 'yes)) (tool "leaves" (lambda (call) (exit 1))))
    (say agent s "go")
    (check-equal? '("done" "failed" "failed" "failed") (sorted-outcomes agent s))
    (check-equal? "end" (last-reply agent s))))

(define (string-search text part)
  (let loop ([i 0])
    (if (string=? (substring text i (+ i (string-length part))) part) i (loop (+ i 1)))))

(test "a long result is shown by its head and tail, cut between lines, and kept whole"
  (let ([text (apply string-append (map (lambda (i) (format "line ~a é\n" i)) (iota 20000)))])
    (with-script (script agent s) '(("go" ((call "long")) "end"))
      ((tool "long" (lambda (call) (done text))))
      (say agent s "go")
      (let* ([part (vector-ref (last-parts agent s) 0)] [shown (get part "text")])
        (check (< (string-length shown) 42000))
        (check (contains? shown "line 0 é\nline 1 é\n"))
        (check (contains? shown "line 19999 é\n"))
        (check (contains? shown " é\n\n["))
        (let ([path (let* ([from (string-search shown "whole is in ")] [to (string-search shown "]\nline")])
                      (substring shown (+ from 12) to))])
          (check-equal? (get part "file") (path-last path))
          (check-equal? text (call-with-input-file path get-string-all)))))))

(test "a result can hold images, and details that only clients see"
  (with-script (script agent s) '(("go" ((call "look")) "end"))
    ((tool "look"
       (lambda (call)
         (done (list (make-text "here") (make-image "image/png" (tiny-png 7))) '(("path" . "x.png"))))))
    (say agent s "go")
    (let ([request (car (script-requests script))])
      (check-equal? '(result "here<image>" #f) (caddr (shown request)))
      (check-equal? (image-base64 (make-image "image/png" (tiny-png 7)))
        (image-base64 (cadr (tool-result-parts (caddr (request-messages request)))))))
    (check-equal? '(("path" . "x.png")) (get (last-body agent s "tool-result") "details"))
    (check (not (get (vector-ref (last-parts agent s) 1) "data")))))

(test "edits under one lock follow one another, whatever session they are of"
  (let ([inside 0] [most 0] [mutex (make-mutex)])
    (define (locked call)
      (call-lock! call "file")
      (with-mutex mutex (set! inside (+ inside 1)) (set! most (max most inside)))
      (pause! 5)
      (with-mutex mutex (set! inside (- inside 1)))
      (done "x"))
    (with-script (script agent s) '(("go" ((call "locked") (call "locked") (call "locked")) "end"))
      ((tool "locked" locked))
      (let ([other (create-session! agent (current-directory))])
        (send! agent s "go")
        (send! agent other "go")
        (wait agent s)
        (wait agent other)
        (check-equal? 1 most)
        (check-equal? '("done" "done" "done") (outcomes agent other))))))

(test "the hooks before a tool allow, deny or ask, and a hook that goes wrong denies"
  (parameterize ([hook-limit 300])
    (with-script (script agent s)
      '(("go"
          ((call "echo" ("how" . "raise")) (call "echo" ("how" . "loop")) (call "echo" ("how" . "leave"))
           (call "echo" ("how" . "nonsense")) (call "echo" ("how" . "deny")) (call "echo" ("text" . "ran")))
          "end"))
      (echo
       (hook 'before-tool "guard"
         (lambda (call)
           (case (call-argument call "how")
             [("raise") (car 1)]
             [("loop") (let loop () (loop))]
             [("leave") (exit 0)]
             [("nonsense") 'yes]
             [("deny") (deny "Not today.")]
             [else allow]))))
      (say agent s "go")
      (check-equal? '("denied" "denied" "denied" "denied" "denied" "done") (sorted-outcomes agent s))
      (check (exists (lambda (r) (string=? (caddr r) "Not today.")) (results agent s))))))

(define (asking) (hook 'before-tool "asks" (lambda (call) (ask "May it?"))))
(define (requests agent s) (vector->list (get (session-state agent s) "requests")))
(define (request-for agent s place)
  (let ([suffix (format "_~a" place)])
    (get (find (lambda (r) (contains? (get r "call") suffix)) (requests agent s)) "id")))

(test "an approval is asked for, the first answer holds, and a refusal carries the user's words"
  (with-script (script agent s)
    '(("go" ((call "echo" ("text" . "yes")) (call "echo") (call "echo")) "end")) (echo (asking))
    (send! agent s "go")
    (eventually "all ask" (lambda () (= 3 (length (requests agent s)))))
    (check-equal? 'waiting (wait agent s))
    (let ([one (request-for agent s 1)] [two (request-for agent s 2)] [three (request-for agent s 3)])
      (check-equal? 'out-of-date (call-refused (lambda () (answer! agent s one "maybe"))))
      (answer! agent s one 'allow)
      (check-equal? 'out-of-date (call-refused (lambda () (answer! agent s one 'deny))))
      (answer! agent s two 'deny "Use the other one.")
      (answer! agent s three 'deny))
    (wait agent s)
    (check-equal? '("denied" "denied" "done") (sorted-outcomes agent s))
    (check (exists (lambda (r) (contains? (caddr r) "They said: Use the other one.")) (results agent s)))))

(test "a cancel ends what waits for an answer, and a late answer has no effect"
  (with-script (script agent s) '(("go" ((call "echo")) "end")) (echo (asking))
    (send! agent s "go")
    (wait agent s)
    (let ([id (request-for agent s 1)])
      (cancel-turn! agent s)
      (wait agent s)
      (check-equal? '("cancelled") (outcomes agent s))
      (check-equal? 'out-of-date (call-refused (lambda () (answer! agent s id 'allow)))))))

(test "without a user, approvals are refused and questions fail"
  (with-script (script agent s) '(("go" ((call "echo") (call "asker")) "end"))
    (echo (tool "asker" (lambda (call) (done (ask-user! call "Which?"))))
      (hook 'before-tool "asks" (lambda (call) (if (string=? (call-name call) "echo") (ask "May it?") allow))))
    (change-settings! agent s '((unattended . #t)))
    (say agent s "go")
    (check-equal? '("denied" "failed") (sorted-outcomes agent s))))

(test "a tool can ask the user, more than once"
  (with-script (script agent s) '(("go" ((call "asker")) "end"))
    ((tool "asker"
       (lambda (call)
         (let* ([a (ask-user! call "First?")] [b (ask-user! call "Second?")]) (done (string-append a b))))))
    (send! agent s "go")
    (for-each
      (lambda (question answer)
        (eventually "it asks"
          (lambda () (exists (lambda (r) (equal? question (get r "question"))) (requests agent s))))
        (answer! agent s (get (car (requests agent s)) "id") answer))
      '("First?" "Second?") '("a" "b"))
    (wait agent s)
    (check-equal? "ab" (caddr (car (results agent s))))))

(test "a hook after a tool changes what the model reads, and one that raises withholds it"
  (with-script (script agent s)
    '(("go" ((call "echo" ("text" . "secret")) (call "echo" ("text" . "fine"))) "end"))
    (echo
     (hook 'after-tool "after"
       (lambda (call outcome)
         (if (string=? (outcome-text outcome) "secret") (car 1) (done (string-append "seen: " (outcome-text outcome)))))))
    (say agent s "go")
    (check-equal? '("done" "done") (outcomes agent s))
    (check (exists (lambda (r) (string=? (caddr r) "seen: fine")) (results agent s)))
    (check (not (exists (lambda (r) (contains? (caddr r) "secret")) (results agent s))))
    (check (exists (lambda (r) (contains? (caddr r) "withheld")) (results agent s)))))

(test "what a hook says before a request is told to the model, and one that goes wrong fails the turn"
  (let ([say-what "It is Monday."])
    (with-script (script agent s) '()
      ((hook 'before-request "day"
         (lambda (session)
           (cond
             [(eq? say-what 'raise) (car 1)]
             [(plugin-data session "told") #f]
             [else (save-plugin-data! session "told" #t) say-what]))))
      (say agent s "a" "b")
      (check-equal? '((told "It is Monday.") "a" (reply "ok a") "b") (shown (car (script-requests script))))
      (set! say-what 'raise)
      (say agent s "c")
      (check-equal? "failed" (get (last-body agent s "turn-ended") "reason"))
      (check (contains? (get (last-body agent s "turn-ended") "message") "\"day\"")))))

(test "a hook at a turn's end runs once, and one that raises harms nothing"
  (let ([ends '()] [log (open-output-string)])
    (parameterize ([console-error-port log])
      (with-script (script agent s) '()
        ((hook 'turn-ended "bad" (lambda (session reason) (car 1)))
         (hook 'turn-ended "good" (lambda (session reason) (set! ends (cons (cons (session-id session) reason) ends)))))
        (say agent s "a")
        (check-equal? '(("s" . done)) ends)))
    (check (contains? (get-output-string log) "the hook \"bad\" raised"))))

(test "a cancel ends a tool, and one that does not listen is left behind"
  (define-gate open! wait-at)
  (with-script (script agent s) '(("go" ((call "listens") (call "deaf") (call "waits")) "end"))
    ((tool "listens"
       (lambda (call)
         (intend! call '())
         (let loop () (unless (call-cancelled? call) (pause! 2) (loop)))
         (failed "stopped")))
     (tool "deaf" (lambda (call) (intend! call '()) (wait-at) (done "too late")) #f (lambda (call data) (void)))
     (tool "waits" (lambda (call) (done (ask-user! call "?")))))
    (send! agent s "go")
    (eventually "they run"
      (lambda () (and (= 2 (length (bodies agent s "tool-started"))) (pair? (requests agent s)))))
    (cancel-turn! agent s)
    (check-equal? 'idle (wait agent s))
    (check-equal? '("cancelled" "cancelled" "cancelled") (outcomes agent s))
    (check-equal? "cancelled" (get (last-body agent s "turn-ended") "reason"))
    (open!)
    (say agent s "next")
    (check-equal? "ok next" (last-reply agent s))
    (check-equal? 3 (count-of "tool-result" agent s))))

(test "a call knows its session's folder and keeps a folder of its own while it runs"
  (let ([kept #f])
    (with-script (script agent s) '(("go" ((call "keeps")) "end"))
      ((tool "keeps"
         (lambda (call)
           (set! kept (call-work-folder call))
           (check (file-directory? kept))
           (done (call-folder call)))))
      (say agent s "go")
      (check (file-directory? (caddr (car (results agent s)))))
      (check (not (file-exists? kept))))))

(test "a folder that has gone is said to be gone"
  (with-script (script agent s) '(("go" ((call "echo")) "end")) (echo)
    (delete-directory (get (last-body agent s "created") "folder"))
    (say agent s "go")
    (check-equal? '("not-run") (outcomes agent s))
    (check (contains? (caddr (car (results agent s))) "is not there"))))

(test "an outcome that nobody knows stops the session until the user has seen it"
  (with-script (script agent s) '(("go" ((call "lost")) "end"))
    ((tool "lost" (lambda (call) (intend! call '()) (car 1))))
    (send! agent s "go")
    (check-equal? 'waiting (wait agent s))
    (check-equal? '("unknown") (outcomes agent s))
    (check-equal? 1 (count-of "model-started" agent s))
    (continue! agent s)
    (check-equal? 'idle (wait agent s))
    (check-equal? "end" (last-reply agent s))
    (change-settings! agent s '((unattended . #t)))
    (say agent s "go")
    (check-equal? "failed" (get (last-body agent s "turn-ended") "reason"))))

(test "a tool that raises after it began is asked what became of it"
  (with-script (script agent s) '(("go" ((call "settles")) "end"))
    ((tool "settles" (lambda (call) (intend! call '(("n" . 1))) (car 1))
       (lambda (call data) (done (format "settled ~a" (get data "n"))))))
    (say agent s "go")
    (check-equal? '(("settles" "done" "settled 1")) (results agent s))))

;; The session's thread can have read its state just before a call ended.
(test "a call that has its result is neither asked what became of it nor told to end"
  (let ([asked '()] [earlier #f] [agent-of #f])
    (define (note what) (lambda (call data) (set! asked (cons what asked)) (done "again")))
    (with-script (script agent s) '(("go" ((call "quick")) "end"))
      ((tool "quick"
         (lambda (call)
           (intend! call '())
           (set! earlier (state-of agent-of "s"))
           (done "once"))
         (note 'settled) (note 'cancelled)))
      (set! agent-of agent)
      (say agent s "go")
      (let ([c (car (state-calls earlier))])
        (check-equal? 'started (call-state-status c))
        (start-call! agent s earlier c 'settle)
        (cancel-call! agent s c)
        (pause! 100)
        (check-equal? '() asked)
        (check-equal? '("done") (outcomes agent s))))))

(test "live output is shown until the result is saved"
  (define-gate open! wait-at)
  (let ([seen '()] [mutex (make-mutex)])
    (with-script (script agent s) '(("go" ((call "talks")) "end"))
      ((tool "talks" (lambda (call) (call-progress! call "half ") (call-progress! call "way") (wait-at) (done "all"))))
      (let ([stop! (watch-session agent s
                     (lambda (kind value) (when (eq? kind 'live) (with-mutex mutex (set! seen (cons value seen))))))])
        (send! agent s "go")
        (eventually "it is seen"
          (lambda ()
            (with-mutex mutex
              (contains? (apply string-append (map (lambda (l) (get l "text")) (reverse seen))) "half way"))))
        (open!)
        (wait agent s)
        (stop!)))))

(define (waiting-for agent s) (get (session-state agent s) "reason"))

(test "a call whose thread fails is not run again until the user says so"
  (let ([runs 0] [log (open-output-string)] [limit (hook-limit)])
    (parameterize ([hook-limit limit] [console-error-port log])
      (with-script (script agent s) '(("go" ((call "acts")) "end"))
        ((tool "acts" (lambda (call) (set! runs (+ runs 1)) (hook-limit 'none) (done "acted")))
         (hook 'after-tool "after" (lambda (call outcome) outcome)))
        (send! agent s "go")
        (check-equal? 'waiting (wait agent s))
        (check (contains? (waiting-for agent s) "the agent failed on this session: "))
        (pause! 100)
        (check-equal? 1 runs)
        (check (< (string-length (get-output-string log)) 500))
        (hook-limit limit)
        (cancel-turn! agent s)
        (check-equal? 'idle (wait agent s))
        (check-equal? '("cancelled") (outcomes agent s))
        (say agent s "next")
        (check-equal? "ok next" (last-reply agent s))))))

(define (spin ms)
  (let ([end (+ (monotonic-milliseconds) ms)]) (let loop () (when (< (monotonic-milliseconds) end) (loop)))))

(test "what takes too long is not ended in the middle of a change to what the agent keeps"
  (with-script (script agent s) '() ()
    (let ([changed #f] [went-on #f])
      (check-equal? '(left)
        (run-apart 20 (lambda () #f)
          (lambda ()
            (with-store (agent-store agent) (spin 300) (set! changed #t))
            (spin 1000)
            (set! went-on #t))))
      (check (not changed))
      (eventually "the change is whole" (lambda () changed))
      (pause! 1200)
      (check (not went-on)))))
