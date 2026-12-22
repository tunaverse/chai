;;; Agents that are files, what a project brings, and starting one agent from
;;; another.
(import (chezscheme) (test) (support) (scripted) (program) (chai engine) (chai plugin)
  (only (ai format) request-system) (only (chai engine system) path-join ensure-folder! remove-tree! random-id)
  (only (chai engine core) registry-at) (only (chai engine registry) registered-agents))

;; Outside every project, as this one could be in some, and /tmp can have what
;; others put there.
(define-syntax with-home
  (syntax-rules ()
    [(_ (folder work) body ...)
     (let* ([folder (path-join "/var/tmp" (string-append "chai-test-" (random-id)))] [work (path-join folder "work")])
       (ensure-folder! work)
       (dynamic-wind forget-ran! (lambda () body ...) (lambda () (remove-tree! folder))))]))

(define-syntax with-engine
  (syntax-rules ()
    [(_ (engine folder script) add body ...)
     (call-with-engine folder (program-plugins folder script (lambda () (with-projects folder) add)) (lambda (engine) body ...))]))

(define (lines . texts) (apply string-append (map (lambda (t) (string-append t "\n")) texts)))
(define (agent-file folder name) (path-join (settings-of folder) "agents" (string-append name ".md")))
(define (agents engine folder)
  (map (lambda (a) (cons (get a "name") a)) (registered-agents (registry-at engine folder))))
(define (agent engine folder name) (cond [(assoc name (agents engine folder)) => cdr] [else #f]))
(define (names engine folder) (sort string<? (map car (agents engine folder))))
(define (asks engine s)
  (map (lambda (r) (cons (get r "kind") r)) (vector->list (get (session-state engine s) "requests"))))
(define (trust-asked engine s) (cond [(assoc "trust" (asks engine s)) => cdr] [else #f]))

(define reviewer
  (lines "---" "description: Reviews a change. Fixes nothing." "model: [none/x, scripted/big]   # the first there is" "effort: high"
    "tools: read, bash" "rules: { edit: deny, \"bash git push*\": deny }" "subagents: []" "---" "Review it."))

(test "an agent is a file, read again when it changes, and a session runs on with it when it is gone"
  (with-home (folder work)
    (put! (agent-file folder "reviewer") reviewer)
    (let ([script (make-script '(("go" ((call "bash" ("command" . "git push"))) "end")))])
      (with-engine (engine folder script) (void)
        (check-equal? '("chai" "explore" "plan" "reviewer") (names engine work))
        (let ([s (create-session! engine work '((agent . "reviewer")))])
          (put! (agent-file folder "reviewer") (lines "---" "description: Another one, longer" "---" "Text"))
          (check-equal? "Another one, longer" (get (agent engine work "reviewer") "description"))
          (delete-file (agent-file folder "reviewer"))
          (check-equal? #f (agent engine work "reviewer"))
          (say engine s "go")
          (check-equal? '("scripted" "big" "high")
            (map (lambda (name) (get (last-body engine s "model-started") name)) '("provider" "model" "effort")))
          (check-equal? "Review it." (car (reverse (request-system (car (script-requests script))))))
          (check-equal? '("bash" "read")
            (sort string<? (map (lambda (t) (get t "name")) (vector->list (get (last-body engine s "context-opened") "tools")))))
          (check-equal? '("denied") (outcomes engine s))
          (check (contains? (caddr (car (results engine s))) "of the agent reviewer")))))))

(test "a file that is wrong is listed with what is wrong, and cannot be chosen"
  (with-home (folder work)
    (for-each (lambda (name text) (put! (agent-file folder name) text)) '("open" "bare" "odd" "named" "rules")
      (list (lines "---" "tools: [a" "---" "x") "just text" (lines "---" "colour: red" "---") (lines "---" "name: other" "---")
        (lines "---" "rules: { edit: maybe }" "---")))
    (with-engine (engine folder (make-script '())) (void)
      (for-each
        (lambda (name why) (check (contains? (or (get (agent engine work name) "problem") "") why)))
        '("open" "bare" "odd" "named" "rules") '("line 2" "no head" "no field of an agent named \"colour\"" "that of its file" "not a value for rules"))
      (check-raises assertion-violation? (create-session! engine work '((agent . "open")))))))

(test "init.ss defines an agent and changes one of a file"
  (with-home (folder work)
    (put! (agent-file folder "reviewer") reviewer)
    (with-engine (engine folder (make-script '()))
      (begin (define-agent "own" [text "Mine."] [tools '(read)]) (change-agent "reviewer" [effort 'low]))
      (check-equal? '("low" "Review it.") (map (lambda (f) (get (agent engine work "reviewer") f)) '("effort" "text")))
      (check-equal? '#("read") (get (agent engine work "own") "tools")))))

;;; ---------------------------------------------------------------- projects

(define (project! work)
  (put! (path-join work ".chai/agents/local.md") (lines "---" "description: Of here" "---" "Local."))
  (put! (path-join work ".chai/init.ss")
    (lines "(set-default-settings! '((effort . high) (rules (bash \"rm *\" deny))))"
      "(register-tool! (make-agent-tool \"here\" \"\" '() (lambda (call) (done \"here\"))))"
      "(register-hook! 'request \"tells\" (lambda (session) (if (branch-data session \"told\") #f (begin (save-branch-data! session \"told\" #t) \"You are here.\"))))"))
  (put! (path-join work ".agents/skills/deploy/SKILL.md") (lines "---" "description: How to deploy" "---")))
(define go '(("go" ((call "bash" ("command" . "rm x")) (call "here")) "end")))
(define (told? engine s text) (exists (lambda (section) (contains? section text)) (sections-of (last-body engine s "context-opened"))))
(define (sorted-outcomes engine s) (sort string<? (outcomes engine s)))

(test "what a project brings counts once its folder is trusted, for sessions there and below, and the question comes first"
  (with-home (folder work)
    (project! work)
    (ensure-folder! (path-join work "sub"))
    (let ([script (make-script go)])
      (with-engine (engine folder script) (void)
        (let ([s (create-session! engine (path-join work "sub"))] [beside (create-session! engine work)] [outside (create-session! engine folder)])
          (send! engine s "go")
          (check-equal? 'waiting (wait engine s))
          (check-equal? '() (script-requests script))
          (send! engine beside "go")
          (check-equal? #f (agent engine work "local"))
          (let ([request (trust-asked engine s)])
            (check-equal? (vector work) (get request "resources"))
            (answer! engine s (get request "id") 'allow))
          ;; One answer is for all that ask the same.
          (for-each
            (lambda (s)
              (check-equal? 'idle (wait engine s))
              (check-equal? '("denied" "done") (sorted-outcomes engine s))
              (check (told? engine s "deploy: How to deploy"))
              (check-equal? "high" (get (last-body engine s "model-started") "effort"))
              (check-equal? 1 (length (filter (lambda (b) (equal? (get b "text") "You are here.")) (bodies engine s "instruction")))))
            (list s beside))
          (check (exists (lambda (r) (contains? (caddr r) (string-append work "/.chai/init.ss"))) (results engine s)))
          (check-equal? "Of here" (get (agent engine (path-join work "sub") "local") "description"))
          (say engine outside "go")
          (check-equal? #f (trust-asked engine outside))
          (check-equal? '("done" "not-run") (sorted-outcomes engine outside))
          (check-equal? 0 (count-of "instruction" engine outside))
          (check-equal? #f (agent engine folder "local")))))
    ;; The answer lasts.
    (with-engine (engine folder (make-script go)) (void)
      (let ([s (create-session! engine work)])
        (say engine s "go")
        (check-equal? #f (trust-asked engine s))
        (check-equal? '("denied" "done") (sorted-outcomes engine s))))))

(test "without trust, or anybody to ask, what a project brings is left out"
  (with-home (folder work)
    (project! work)
    (with-engine (engine folder (make-script go)) (void)
      (let ([alone (create-session! engine work '((unattended . #t)))] [s (create-session! engine work)])
        (say engine alone "go")
        (check-equal? '("done" "not-run") (sorted-outcomes engine alone))
        (send! engine s "go")
        (check-equal? 'waiting (wait engine s))
        (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s (get (trust-asked engine s) "id") 'stop))))
        (answer! engine s (get (trust-asked engine s) "id") 'deny)
        (check-equal? 'idle (wait engine s))
        (check-equal? '("done" "not-run") (sorted-outcomes engine s))
        (check (not (exists (lambda (section) (contains? section "deploy")) (sections-of (last-body engine s "context-opened")))))
        (say engine s "again")
        (check-equal? 1 (count-of "request" engine s))))))

(test "each project that a folder is in is asked about, and a no is not for those below it"
  (with-home (folder work)
    (project! work)
    (let ([inner (path-join work "inner")])
      (put! (path-join inner ".chai/agents/deep.md") (lines "---" "description: Of inner" "---"))
      (with-engine (engine folder (make-script '())) (void)
        (define (ask-in folder)
          (let ([s (create-session! engine folder)])
            (send! engine s "x")
            (wait engine s)
            s))
        (define (about s) (map (lambda (r) (vector-ref (get (cdr r) "resources") 0)) (asks engine s)))
        (let ([s (ask-in inner)])
          (check-equal? (list inner work) (about s))
          (answer! engine s (get (cdadr (asks engine s)) "id") 'deny)
          (check-equal? (list inner) (about s))
          (answer! engine s (get (trust-asked engine s) "id") 'allow)
          (check-equal? 'idle (wait engine s))
          (check-equal? #f (agent engine inner "local"))
          (check (agent engine inner "deep"))
          (check-equal? #f (agent engine work "deep")))))))

(test "a cancel takes back what waits for the answer, and the question stays"
  (with-home (folder work)
    (project! work)
    (with-engine (engine folder (make-script go)) (void)
      (let ([s (create-session! engine work)])
        (send! engine s "go")
        (wait engine s)
        (check-equal? 1 (length (cancel-turn! engine s)))
        (check (trust-asked engine s))
        (check-equal? 0 (count-of "model-started" engine s))))))

(test "a project's init.ss that does not load stops the sessions there, and is loaded again once it is changed"
  (with-home (folder work)
    (project! work)
    (let* ([init (path-join work ".chai/init.ss")] [right (call-with-input-file init get-string-all)])
      (put! init "(car 1)")
      (parameterize ([console-error-port (open-output-string)])
       (with-engine (engine folder (make-script go)) (void)
        (let ([s (create-session! engine work)])
          (send! engine s "go")
          (wait engine s)
          (answer! engine s (get (trust-asked engine s) "id") 'allow)
          (eventually "it stops" (lambda () (contains? (or (get (session-state engine s) "reason") "") "did not load: car: 1 is not a pair")))
          (check-equal? 'refused (call-refused (lambda () (send! engine s "x"))))
          (put! init right)
          (continue! engine s)
          (check-equal? 'idle (wait engine s))
          (check-equal? '("denied" "done") (sorted-outcomes engine s))))))))

;;; ---------------------------------------------------------------- subagents

(define (offered engine s) (map (lambda (t) (get t "name")) (vector->list (get (last-body engine s "context-opened") "tools"))))
(define (child-of engine s n) (string-append s "." (get (list-ref (bodies engine s "tool-started") n) "call")))

(test "an agent starts those that it may, by name, and those start none unless they say so"
  (with-home (folder work)
    (put! (agent-file folder "lead") (lines "---" "description: Leads" "subagents: [explore, deep]" "---" "Lead."))
    (put! (agent-file folder "deep") (lines "---" "description: Goes deeper" "subagents: [explore]" "---" "Dig."))
    (put! (agent-file folder "secret") (lines "---" "description: Not for models" "hidden: models" "---" "x"))
    (let ([script
           (make-script
             '(("go" ((call "subagent" ("task" . "one") ("agent" . "explore"))) ((call "subagent" ("task" . "x") ("agent" . "plan"))) "end")
               ("dig" ((call "subagent" ("task" . "two") ("agent" . "deep"))) "end")
               ("two" ((call "subagent" ("task" . "three") ("agent" . "explore"))) "dug")))])
      (with-engine (engine folder script) (void)
        (let ([s (create-session! engine work '((agent . "lead")) "s")])
          (say engine s "go")
          (check-equal? '("done" "failed") (outcomes engine s))
          (check (contains? (caddr (cadr (results engine s))) "There are: explore, deep"))
          (check (told? engine s "explore: Finds things in files"))
          (check (not (told? engine s "plan: ")))
          (let ([child (child-of engine s 0)])
            (check-equal? "explore" (get (session-state engine child) "agent"))
            (check-equal? '("find" "grep" "ls" "read") (sort string<? (offered engine child)))
            (check (not (told? engine child "that subagent can start"))))
          (say engine s "dig")
          (check (contains? (caddr (car (reverse (results engine s)))) "dug\n\n[To ask"))
          (let ([deep (child-of engine s 1)])
            (check (member "subagent" (offered engine deep)))
            (check-equal? '("done") (outcomes engine deep))))
        (let ([s (create-session! engine work)])
          (say engine s "x")
          (check (told? engine s "plan: "))
          (check (not (told? engine s "secret")))))))) 

(test "several questions are asked at once, and each answer goes with its question"
  (with-home (folder work)
    (let ([script
           (make-script
             '(("go" ((call "ask" ("questions" . #((("text" . "Which?") ("choices" . #("a" "b"))) (("text" . "When?") ("choices" . #("Mon" "Tue")) ("several" . #t)) (("text" . "Why?"))))))
                "end")))])
      (with-engine (engine folder script) (void)
        (let ([s (create-session! engine work)])
          (send! engine s "go")
          (wait engine s)
          (let ([request (cdar (asks engine s))])
            (check-equal? '("choice" "choices" "text") (map (lambda (q) (get q "kind")) (vector->list (get request "questions"))))
            (answer! engine s (get request "id") '(("1" . "neither") ("2" . #("Mon" "Tue")) ("3" . "Because."))))
          (wait engine s)
          (check-equal? "Which?\nneither\n\nWhen?\nMon, Tue\n\nWhy?\nBecause." (caddr (car (results engine s)))))))))
