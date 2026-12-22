;;; The program's bash, in an engine that lives. What becomes of a command when
;;; the engine dies is tested with the program itself.
(import (chezscheme) (test) (support) (scripted) (ai) (chai engine)
  (only (chai engine registry) make-call make-services make-session agent-tool-start agent-tool-cancel outcome-kind)
  (only (chai engine system) path-join pause! monotonic-milliseconds) (chai tools bash))

(define (with-commands commands procedure)
  (let ([folder (new-folder)]
        [script
         (make-script
           (list
             (cons "go"
               (append
                 (map (lambda (c)
                        `((call "bash" ("command" . ,(if (pair? c) (car c) c))
                            ,@(if (pair? c) `(("timeout" . ,(cadr c))) '()))))
                      commands)
                 '("end")))))])
    (dynamic-wind
      void
      (lambda ()
        (call-with-engine folder (scripted-plugins script (lambda () (register-tool! bash-tool)))
          (lambda (engine) (procedure engine (create-session! engine (work-folder-of folder) '() "s") folder))))
      (lambda () (remove-folder folder)))))

(define (run . commands)
  (with-commands commands
    (lambda (engine s folder)
      (say engine s "go")
      (map cdr (results engine s)))))

(test "a command gives its output and its exit status"
  (check-equal?
    '(("done" "a\nb\n") ("failed" "no\n[exit status 3]") ("done" "(no output)") ("failed" "x\n[exit status 1]")
      ("done" "2") ("failed" "Terminated\n[exit status 143]"))
    (run "echo a; echo b >&2" "echo no; exit 3" "true" "printf x; false" "cat; echo $((1+1)) | tr -d '\\n'"
      "kill $$")))

(test "a command runs in the session's folder, with the session's environment over the engine's"
  (with-commands '("pwd; echo $GREETING; test -n \"$PATH\" && echo path")
    (lambda (engine s folder)
      (change-settings! engine s '((environment . (("GREETING" . "hello")))))
      (say engine s "go")
      (check-equal? (list "bash" "done" (format "~a\nhello\npath\n" (work-folder-of folder)))
        (car (results engine s))))))

(define (took thunk)
  (let ([start (monotonic-milliseconds)]) (thunk) (- (monotonic-milliseconds) start)))

(define (alive? marker)
  (= 0 (system (format "ps -eo args | grep -q '^sleep ~a$'" marker))))

(test "a command that runs too long is stopped with all it started, and its output is kept"
  (let ([result (car (run '("echo before; sleep 47.11 & sleep 47.11" 0.3)))])
    (check-equal? "failed" (car result))
    (check (contains? (cadr result) "before\n[The command was stopped: it ran longer than 0.3 seconds"))
    (check (not (alive? "47.11"))))
  (let ([result (car (run '("trap '' TERM; echo deaf; while true; do sleep 0.01; done" 0.2)))])
    (check (contains? (cadr result) "deaf\n[The command was stopped")))
  (check (contains? (cadr (car (run '("true" 0)))) "timeout must be")))

(test "a command returns although a process it leaves behind still has its output"
  (check (< (took (lambda () (check-equal? '(("done" "started\n")) (run "sleep 4 & echo started")))) 3500)))

(test "a command that writes without end is stopped, and what is kept of much output has both its ends"
  (parameterize ([most-output 20000000])
    (let ([result (car (run "echo first; yes"))])
      (check-equal? "failed" (car result))
      (check (contains? (cadr result) "first\ny\n"))
      (check (contains? (cadr result) "wrote more than 20000000 bytes"))))
  (let ([result (car (run "echo first; yes | head -c 12000000; echo last"))])
    (check-equal? "done" (car result))
    (check (contains? (cadr result) "first\n"))
    (check (contains? (cadr result) "last\n"))))

(test "a cancel ends a command and all that it started"
  (with-commands '("echo on; sleep 48.12 & sleep 48.12")
    (lambda (engine s folder)
      (send! engine s "go")
      (eventually "it runs" (lambda () (alive? "48.12")))
      (check (< (took (lambda () (cancel-turn! engine s) (wait engine s))) 3000))
      (check-equal? '("cancelled") (outcomes engine s))
      (check (not (alive? "48.12"))))))

(test "output is shown as it comes, and never half a character"
  (with-commands '("for i in 1 2 3 4 5 6; do printf '\\xe2'; sleep 0.06; printf '\\x82\\xac'; sleep 0.06; done")
    (lambda (engine s folder)
      (let* ([texts '()]
             [stop!
              (watch-session engine s
                (lambda (kind value)
                  (when (and (eq? kind 'live) (equal? (get value "kind") "output"))
                    (set! texts (cons (get value "text") texts)))))])
        (say engine s "go")
        (stop!)
        (check (> (length texts) 2))
        (check (for-all (lambda (c) (char=? c #\€)) (string->list (apply string-append texts))))
        (check-equal? "€€€€€€" (caddr (car (results engine s))))))))

;; Between the intent and the command there is a moment in which there is
;; nothing to signal yet.
(test "a cancel that comes just before the command begins ends it too"
  (let* ([folder (new-folder)] [marker (path-join folder "ran")])
    (define call
      (make-call "c" "bash" (list (cons "command" (format "sleep 2; echo x > '~a'" marker)) (cons "timeout" 10))
        (make-session #f "s" (work-folder-of folder)) '(("PATH" . "/usr/bin:/bin")) '()
        (make-services (lambda (data) ((agent-tool-cancel bash-tool) call data)) void (lambda (text) (void)) void
          (lambda () #f) (lambda () folder) (lambda (call words) words))))
    (let ([ms (took (lambda () (check (not (eq? 'done (outcome-kind ((agent-tool-start bash-tool) call)))))))])
      (check (< ms 1500)))
    (pause! 2200)
    (check (not (file-exists? marker)))
    (remove-folder folder)))

(test "a command has the time that the session gives it, unless the call says otherwise"
  (let ([folder (new-folder)]
        [script
         (make-script
           '(("go" ((call "bash" ("command" . "sleep 0.6; echo a")) (call "bash" ("command" . "sleep 0.6; echo b") ("timeout" . 5))) "end")))])
    (call-with-engine folder (scripted-plugins script (lambda () (register-tool! bash-tool)))
      (lambda (engine)
        (create-session! engine folder '((command-time . 1/5)) "s")
        (say engine "s" "go")
        (check-equal? '("done" "failed") (sort string<? (outcomes engine "s")))))
    (remove-folder folder)))

(test "a command does not get the keys of the providers, and they are not saved with a session"
  (putenv "CHAI_TEST_KEY" "secret-1")
  (let ([folder (new-folder)]
        [script (make-script '(("go" ((call "bash" ("command" . "env; echo $OTHER"))) "end")))])
    (define (key-provider) (openai-compatible "x" "https://x.example/v1" (key-from-variable "CHAI_TEST_KEY")))
    (call-with-engine folder
      (scripted-plugins script (lambda () (register-tool! bash-tool))
        (lambda () (register-provider! "x" (key-provider)))
        ;; What has its name now has its key from elsewhere.
        (lambda () (register-provider! "x" (openai-compatible "x" "https://x.example/v1" (fixed-key "k")))))
      (lambda (engine)
        (let* ([given '((environment . (("CHAI_TEST_KEY" . "secret-2") ("OTHER" . "other"))))]
               [s (create-session! engine (work-folder-of folder) given)])
          (say engine s "go")
          (let ([out (caddr (car (results engine s)))])
            (check (contains? out "PATH="))
            (check (contains? out "\nother\n"))
            (check (not (contains? out "secret"))))
          (change-settings! engine s given)
          (check-equal? '#t (for-all (lambda (r) (not (contains? (format "~s" r) "secret"))) (records engine s))))))
    (remove-folder folder)))

(test "a registered environment wraps what a command runs in"
  (let ([folder (new-folder)] [script (make-script '(("go" ((call "bash" ("command" . "echo $GREETING \"$0\""))) "end")))])
    (call-with-engine folder
      (scripted-plugins script
        (lambda ()
          (register-tool! bash-tool)
          (register-environment! "greets" (lambda (call words) (cons* "env" "GREETING=hello" words)))))
      (lambda (engine)
        (create-session! engine folder '() "s")
        (say engine "s" "go")
        (check-equal? '(("bash" "done" "hello bash\n")) (results engine "s"))))
    (remove-folder folder)))
