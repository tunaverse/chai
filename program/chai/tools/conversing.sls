(library (chai tools conversing)
  (export ask-tool subagent-tool)
  (import (chezscheme) (chai plugin))

  (define (ask-question call)
    (let ([question (call-argument call "question")])
      (if (string? question) (done (ask-user! call question)) (failed "question must be a string"))))

  (define ask-tool
    (make-agent-tool "ask" "Asks the user a question, and waits for the answer."
      '(("type" . "object")
        ("properties" ("question" ("type" . "string") ("description" . "The question")))
        ("required" . #("question")))
      ask-question #f #f '(reads-only needs-user)))

  (define (ending reason)
    (case reason
      [(cancelled) "The subagent was stopped"]
      [(refused) "The model refused to go on"]
      [(cut) "The subagent's last reply was cut at the output limit"]
      [(limit) "The subagent reached a limit"]
      [else "The subagent failed"]))

  ;; Harmless to repeat: a session, and a message in it, are made once.
  (define (run call)
    (define child
      (create-child-session! call
        (let ([model (call-argument call "model")]) (if model (list (cons 'model model)) '()))))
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
    (cond
      [(not (string? (call-argument call "task"))) (failed "task must be a string")]
      [(not (or (not model) (string? model))) (failed "model must be a string")]
      ;; Only a call that has begun is told of a cancel.
      [else (intend! call '()) (run call)]))

  (define subagent-tool
    (make-agent-tool "subagent"
      "Gives a task to another agent with a conversation of its own, and gives its last reply. It knows only what the task says."
      '(("type" . "object")
        ("properties"
          ("task" ("type" . "string") ("description" . "The task, with all that it needs to know"))
          ("model" ("type" . "string") ("description" . "Another model than this one's")))
        ("required" . #("task")))
      start
      (lambda (call data) (if (session-present? (child-session call)) (run call) 'not-started))
      (lambda (call data) (cancel-session! (child-session call))))))
