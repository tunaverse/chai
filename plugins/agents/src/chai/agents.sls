;;; The agents that come with Chai, and those that are files: a head with the
;;; fields, and the agent's text after it.
(library (chai agents)
  (export add-agents! agents-in startable)
  (import (chezscheme) (chai plugin) (chai front-matter) (chai paths) (chai rules))

  (define lists '("tools" "without-tools" "skills" "context-files" "subagents"))

  (define (split text)
    (let loop ([i 0] [from 0] [found '()])
      (define (with) (let ([word (trimmed (substring text from i))]) (if (string=? word "") found (cons word found))))
      (cond
        [(= i (string-length text)) (reverse (with))]
        [(char=? (string-ref text i) #\,) (loop (+ i 1) (+ i 1) (with))]
        [else (loop (+ i 1) from found)])))

  ;; The fields of an agent in TEXT, as register-agent! takes them.
  (define (fields-of name text)
    (define (wrong n line) (error #f (format "line ~a: ~s is no field with a value" n line)))
    (let-values ([(head body) (split-front-matter text)])
      (define (field entry)
        (let ([value (entry-value (cdr entry))])
          (cons (car entry)
            (cond
              [(and (member (car entry) lists) (string? value)) (list->vector (split value))]
              [(string=? (car entry) "rules")
               (unless (and (list? value) (for-all pair? value)) (error #f "rules is a map of rules with allow, ask or deny"))
               (named-rules value)]
              [else value]))))
      (when (null? head) (error #f "it has no head between two lines of ---"))
      (let* ([fields (map field (named-entries head wrong))] [named (assoc "name" fields)])
        (when (and named (not (equal? (cdr named) name))) (error #f "its name is that of its file, and not that in its head"))
        (append (remp (lambda (f) (string=? (car f) "name")) fields)
          (if (string=? body "") '() (list (cons "text" body)))))))

  (define (agent-files folder)
    (if (file-directory? folder)
        (filter (lambda (path) (string=? (path-extension path) "md"))
          (map (lambda (name) (in-folder folder name)) (sort string<? (directory-list folder))))
        '()))

  (define (add-file! path)
    (define name (path-root (path-last path)))
    (guard (c [#t (register-agent! name (list (cons "problem" (string-append path ": " (condition-text c)))))])
      (register-agent! name (fields-of name (file-text path)))))

  ;; Gives a procedure that gives the registrations of the agents in FOLDER as
  ;; its files are now. FROM and BASE are as registrations takes them.
  (define (agents-in folder from base)
    (define read (cons #f #f))
    (lambda ()
      (let* ([files (agent-files folder)] [now (map file-stamp files)])
        (unless (equal? now (car read))
          (set! read (cons now (registrations from base (lambda () (for-each add-file! files))))))
        (cdr read))))

  ;; Which agents that of SESSION may start: those that its subagents name, or
  ;; all; but one that was itself started only those that it names.
  (define (startable session)
    (define names (json-ref (session-agent session) "subagents"))
    (define (may? agent)
      (and (not (member (json-ref agent "hidden") '("models" "both"))) (not (json-ref agent "problem"))
           (or (not names)
               (exists (lambda (pattern) (matches? pattern (json-ref agent "name"))) (names-in names)))))
    (if (and (not names) (session-parent session)) '() (filter may? (session-agents session))))

  (define (subagents-told session)
    (define found (startable session))
    (define (line agent)
      (let ([description (json-ref agent "description")])
        (format "\n~a~a" (json-ref agent "name") (if description (string-append ": " description) ""))))
    (and (pair? found)
         (apply string-append "The agents that subagent can start:\n" (map line found))))

  ;; What a shell does better, and is offered beside one only when it is asked
  ;; for by name.
  (define for-want-of-a-shell '("grep" "find" "ls"))

  (define (fitting-tools session offered)
    (define chosen (session-setting session 'tools))
    (define (asked-for? name) (and chosen (member name (names-in chosen))))
    (define limited? (or (session-parent session) (json-ref (session-agent session) "subagents")))
    (define starts-none? (and limited? (null? (startable session))))
    (remp
      (lambda (name)
        (or (and (string=? name "subagent") starts-none?)
            (and (string=? name "work") (not (member "bash" offered)) (or starts-none? (not (member "subagent" offered))))
            (and (member name for-want-of-a-shell) (member "bash" offered) (not (asked-for? name)))))
      offered))

  (define (add-agents! folder)
    (define files (agents-in folder folder #f))
    (register-setting! 'subagents '(agent) names?)
    (define-agent "chai" [description "Does what it is asked, with every tool."])
    (define-agent "plan"
      [description "Looks into a task and says how to do it. Changes nothing."]
      [mode "read-only"]
      [text "Work out how to do what the user asks, and change nothing. Read what matters first. Ask when what is wanted is not clear. Then give a plan: what to change and where, in which order, what can go wrong, and how to check it. Whoever carries it out knows only what the plan says."])
    (define-agent "explore"
      [description "Finds things in files and answers questions about them. Changes nothing."]
      [mode "read-only"]
      [tools '("read" "grep" "find" "ls")]
      [text "Find what you are asked about and answer with it, and with where it is: the file and the line. Search widely first, then read only what matters. Say what you did not find."])
    (register-source! "agents" (lambda (session-folder) (list (files))))
    (register-prompt-section! "agents" subagents-told)
    (register-hook! 'tools "agents" fitting-tools)
    (set-default-settings! '((agent . "chai")))))
