;;; What an engine was doing when it was killed. The program in
;;; tests/recovery runs one until it kills itself; the test then opens the
;;; same folder with the same plugins, in which nothing kills.
(library (scenarios)
  (export scenario-plugins begin-scenario! kill-self! ran)
  (import (chezscheme) (ai) (chai engine) (chai plugin) (chai tools work) (scripted) (support)
    (only (chai engine system) path-join pause!))

  (define (kill-self!)
    (load-shared-object #f)
    ((foreign-procedure "kill" (int int) int) ((foreign-procedure "getpid" () int)) 9)
    (sleep (make-time 'time-duration 0 60)))

  (define (note! folder text)
    (call-with-port (open-file-output-port (path-join folder "ran") (file-options no-fail no-truncate append)
                      (buffer-mode none))
      (lambda (out) (put-bytevector out (string->utf8 (string-append text "\n"))))))

  ;; What the tools did, in order.
  (define (ran folder)
    (let ([path (path-join folder "ran")])
      (if (file-exists? path)
          (call-with-input-file path
            (lambda (in)
              (let loop ([lines '()])
                (let ([line (get-line in)]) (if (eof-object? line) (reverse lines) (loop (cons line lines)))))))
          '())))

  ;; So that what is sent while a summary is made was sent when the engine dies.
  (define-gate all-said! wait-until-all-said)

  ;; DIE! is kill-self! in the engine that dies, and void in the one after.
  (define (scenario-plugins folder die!)
    (define (kill-at place call) (when (equal? (call-argument call "die") place) (die!)))
    (define (run call)
      (kill-at "before" call)
      (when (call-argument call "lock") (call-lock! call (call-argument call "lock")))
      (intend! call '(("x" . 1)))
      (kill-at "intended" call)
      (note! folder (call-argument call "text"))
      (when (call-argument call "background") (call-background! call))
      (kill-at "ran" call)
      (done (call-argument call "text")))
    ;; Run again, it makes the same calls, and each gives what it gave before.
    (define (make-calls call)
      (define texts (map (lambda (text) (outcome-text (call-tool! call "act" (list (cons "text" text) (cons "die" (if (equal? text "b") "ran" "")))))) '("a" "b" "c")))
      (done (format "~{~a~^ ~}" texts)))
    (define (settle call data)
      (when (call-argument call "lock")
        (pause! 300)
        (note! folder "settled"))
      (cond
        [(member (call-argument call "text") (ran folder)) (done "settled")]
        [else 'not-started]))
    (define (help call)
      (let ([child (create-child-session! call)])
        (send-message! child "help" '((request . "task")))
        (call-background! call)
        (let-values ([(reason why) (wait-for-session child)]) (done "helped"))))
    (define (child call)
      (let ([child (create-child-session! call)])
        (send-message! child "child" '((request . "task")))
        (when (call-cancelled? call) (cancel-session! child))
        (let-values ([(reason why) (wait-for-session child)]) (done (session-last-reply child)))))
    (scripted-plugins
      (make-script
        `(("reply" ("half" (do ,die!) "whole"))
          ("reply2" ((slowly 40 5)))
          ("before" ((call "act" ("text" . "a") ("die" . "before"))) "end")
          ("intended" ((call "act" ("text" . "a") ("die" . "intended"))) "end")
          ("ran" ((call "act" ("text" . "a") ("die" . "ran"))) "end")
          ("lost" ((call "lost" ("text" . "a") ("die" . "ran"))) "end")
          ("hook" ((call "act" ("text" . "a") ("die" . "hook"))) "end")
          ("between" ((call "act" ("text" . "a"))) ((do ,die!) "end"))
          ("asks" ((call "asks")) "end")
          ("locked" ((call "act" ("text" . "a") ("die" . "ran") ("lock" . "f"))) "end")
          ("waits" ((call "late" ("text" . "b") ("lock" . "f"))) "end")
          ("parent" ((call "child")) "end")
          ("child" ((call "act" ("text" . "a") ("die" . "ran"))) "found")
          ("cancelled" ((call "deaf")) "end")
          ("background" ((call "act" ("text" . "a") ("die" . "ran") ("background" . #t))) "end")
          ("nested" ((call "maker")) "end")
          ("messages" ((call "helper")) ((call "work" ("action" . "message") ("work" . "helper-1") ("text" . "hi"))) "end")
          ("help" ((slowly 200 5))))
        `("SUM" (do ,(lambda () (unless (eq? die! void) (wait-until-all-said)) (die!))) "MARY"))
      (tool "act" run settle)
      (tool "late" run settle)
      (tool "lost" run)
      (tool "helper" (lambda (call) (intend! call '()) (help call)) (lambda (call data) (help call)) (lambda (call data) (cancel-session! (child-session call))))
      (lambda () (register-tool! work-tool))
      (hook 'result "dies too" (lambda (call outcome) (when (equal? (call-name call) "work") (die!)) outcome))
      (tool "maker" (lambda (call) (intend! call '()) (make-calls call)) (lambda (call data) (make-calls call)))
      (tool "asks" (lambda (call) (done (ask-user! call "?"))))
      (tool "deaf"
        (lambda (call) (intend! call '()) (let loop () (pause! 5) (unless (eq? die! void) (loop))) (done "x")))
      (tool "child" (lambda (call) (create-child-session! call) (intend! call '()) (child call))
        (lambda (call data) (child call)) (lambda (call data) (cancel-session! (child-session call))))
      (hook 'result "dies" (lambda (call outcome) (kill-at "hook" call) outcome))
      (listener 'turn-ended "notes" (lambda (session ended) (note! folder "ended") (die-at-end folder die!)))))

  (define (die-at-end folder die!) (when (file-exists? (path-join folder "die-at-end")) (die!)))

  (define (busy? engine session what) (equal? what (get (session-state engine session) "reason")))

  ;; Does what NAME says until the engine is killed.
  (define (begin-scenario! engine folder name)
    (define work (work-folder-of folder))
    (unless (exists (lambda (e) (equal? (get e "session") "s")) (list-sessions engine))
      (create-session! engine work '() "s")
      (case name
        [("branch-summary")
         (say engine "s" "m0" "m1")
         (move! engine "s" (said-id engine "s" "m1") '((summary . #t)))
         (send! engine "s" "n")
         (all-said!)]
        [("compaction")
         (say engine "s" "m0" "m1" "m2")
         (compact! engine "s")
         (all-said!)]
        [("asks")
         (send! engine "s" "asks")
         (eventually "it asks" (lambda () (busy? engine "s" "question")))
         (kill-self!)]
        [("queue")
         (send! engine "s" "reply2")
         (eventually "it replies" (lambda () (busy? engine "s" "replying")))
         (send! engine "s" "f1")
         (send! engine "s" "f2")
         (kill-self!)]
        [("labelled")
         (send! engine "s" "reply2")
         (eventually "it replies" (lambda () (busy? engine "s" "replying")))
         (label! engine "s" (said-id engine "s" "reply2") "here")
         (kill-self!)]
        [("cancelled")
         (send! engine "s" "cancelled")
         (eventually "it runs" (lambda () (pair? (bodies engine "s" "tool-started"))))
         (cancel-turn! engine "s")
         (kill-self!)]
        [("locked")
         (create-session! engine work '() "t")
         (send! engine "s" "locked")]
        [("ended")
         (call-with-output-file (path-join folder "die-at-end") (lambda (out) (display "x" out)))
         (send! engine "s" "x")]
        [("begun-before" "begun-intended" "begun-ran")
         (start-work! (view engine "s") "act" (list (cons "text" "a") (cons "die" (substring name 6 (string-length name))))
           '((origin . user) (end . starts-turn)))]
        [("held")
         (send! engine "s" "reply")]
        [else (send! engine "s" name)]))
    (pause! 20000)
    (error 'begin-scenario! "nothing killed it" name)))
