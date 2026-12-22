(library (chai tools conversing)
  (export ask-tool subagent-tool)
  (import (chezscheme) (chai plugin) (chai agents))

  ;; One field for each question, named by its place.
  (define (fields-of questions)
    (define (field question n)
      (define text (json-ref question "text"))
      (define choices (json-ref question "choices"))
      (unless (string? text) (error 'ask "each question must have a text"))
      (unless (or (not choices) (and (vector? choices) (for-all string? (vector->list choices))))
        (error 'ask "choices must be a list of strings"))
      (list (cons 'name (number->string n)) (cons 'text text)
        (cons 'kind (cond [(or (not choices) (equal? choices '#())) 'text] [(json-ref question "several") 'choices] [else 'choice]))
        (cons 'choices (or choices '#()))))
    (map field questions (map add1 (iota (length questions)))))

  (define (ask-questions call)
    (define given (call-argument call "questions"))
    (cond
      [(not (and (vector? given) (> (vector-length given) 0) (for-all pair? (vector->list given))))
       (failed "questions must be a list of questions")]
      [else
       (let* ([fields (fields-of (vector->list given))] [answers (ask-user! call fields)])
         (define (said field)
           (let ([answer (json-ref answers (cdr (assq 'name field)))])
             (if (vector? answer) (format "~{~a~^, ~}" (vector->list answer)) answer)))
         (done
           (if (null? (cdr fields))
               (said (car fields))
               (format "~{~a~^\n\n~}" (map (lambda (field) (format "~a\n~a" (cdr (assq 'text field)) (said field))) fields)))))]))

  (define ask-tool
    (make-agent-tool "ask"
      "Asks the user, and waits for the answers. Put all that you want to know into one call. The user can always answer in words of their own."
      '(("type" . "object")
        ("properties"
          ("questions" ("type" . "array")
            ("items" ("type" . "object")
              ("properties" ("text" ("type" . "string") ("description" . "The question"))
                ("choices" ("type" . "array") ("items" ("type" . "string")) ("description" . "Answers to choose from"))
                ("several" ("type" . "boolean") ("description" . "Whether more than one can be chosen")))
              ("required" . #("text")))))
        ("required" . #("questions")))
      ask-questions #f #f '(reads-only needs-user)))

  (define (ending reason)
    (case reason
      [(cancelled) "The subagent was stopped"]
      [(refused) "The model refused to go on"]
      [(cut) "The subagent's last reply was cut at the output limit"]
      [(limit) "The subagent reached a limit"]
      [else "The subagent failed"]))

  ;; Harmless to repeat: a session, and a message in it, are made once.
  (define (run call)
    (define (setting name)
      (let ([value (call-argument call (symbol->string name))]) (if value (list (cons name value)) '())))
    (define child (create-child-session! call (append (setting 'agent) (setting 'model))))
    (send-message! child (call-argument call "task") '((request . "task")))
    ;; The cancel may have come before there was a child to tell.
    (when (call-cancelled? call) (cancel-session! child))
    (let-values ([(reason why) (wait-for-session child)])
      (let ([said (session-last-reply child)] [details (list (cons "session" (session-id child)))])
        (if (eq? reason 'done)
            (done (or said "") details)
            (failed
              (string-append (ending reason) (if why (string-append ": " why) ".")
                (if said (string-append "\nThe last it said:\n" said) ""))
              details)))))

  (define (start call)
    (define model (call-argument call "model"))
    (define agent (call-argument call "agent"))
    (define agents (map (lambda (a) (json-ref a "name")) (startable (call-session call))))
    (cond
      [(not (string? (call-argument call "task"))) (failed "task must be a string")]
      [(not (or (not model) (string? model))) (failed "model must be a string")]
      [(and agent (not (member agent agents)))
       (failed (format "There is no agent ~s that you can start. There are: ~{~a~^, ~}" agent agents))]
      ;; Only a call that has begun is told of a cancel.
      [else (intend! call '()) (run call)]))

  (define subagent-tool
    (make-agent-tool "subagent"
      "Gives a task to another agent with a conversation of its own, and gives its last reply. It knows only what the task says."
      '(("type" . "object")
        ("properties"
          ("task" ("type" . "string") ("description" . "The task, with all that it needs to know"))
          ("agent" ("type" . "string") ("description" . "The agent to give it to, when one of those you know of fits"))
          ("model" ("type" . "string") ("description" . "Another model than this one's")))
        ("required" . #("task")))
      start
      (lambda (call data) (if (session-present? (child-session call)) (run call) 'not-started))
      (lambda (call data) (cancel-session! (child-session call)))
      ;; What the other agent does is judged where it does it.
      '(reads-only (touches (action . subagent) (names "agent"))))))
