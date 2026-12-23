(library (chai tools subagent)
  (export subagent-tool)
  (import (chezscheme) (chai plugin) (chai agents))

  (define (ending reason)
    (case reason
      [(cancelled) "The subagent was stopped"]
      [(refused) "The model refused to go on"]
      [(cut) "The subagent's last reply was cut at the output limit"]
      [(limit) "The subagent reached a limit"]
      [else "The subagent failed"]))

  (define (setting call name)
    (let ([value (call-argument call (symbol->string name))]) (if value (list (cons name value)) '())))

  ;; An agent that has its parent's conversation has its parent's prompt too,
  ;; so what it is to be stands before its task. A model that is not told that
  ;; the call it sees asked for was made tries to make it.
  (define (first-message child task)
    (define agent (session-agent child))
    (define text (json-ref agent "text"))
    (if (equal? (json-ref agent "context") "parent")
        (string-append
          (format "What the last message above asks for is already done: its agent has called subagent, and you are that subagent, the agent ~a. You have a copy of its conversation to look things up in. Do the task below yourself, and nothing else. Your last reply goes to that agent, and not to the user."
            (json-ref agent "name"))
          (if text (string-append "\n\n" text) "") "\n\nThe task:\n" task)
        task))

  ;; The agent that was asked before under NAME, the last part of its
  ;; session's id; or #f.
  (define (earlier-agent call name)
    (define id (string-append (session-id (call-session call)) "." name))
    (find (lambda (child) (string=? (session-id child) id)) (session-children (call-session call))))
  (define (name-of child call)
    (let ([id (session-id child)])
      (substring id (+ 1 (string-length (session-id (call-session call)))) (string-length id))))

  (define (stop child)
    (cancel-session! child)
    (stop-work! child))

  ;; Harmless to repeat: a session, and a message in it, are made once.
  (define (run call)
    (define again (call-argument call "again"))
    (define child
      (if again (earlier-agent call again) (create-child-session! call (append (setting call 'agent) (setting call 'model)))))
    (define task (call-argument call "task"))
    (send-message! child (if again task (first-message child task))
      (cons (cons 'request (string-append "task " (call-id call))) (if again (list (cons 'settings (setting call 'model))) '())))
    (when (eq? (call-argument call "background") #t) (call-background! call))
    ;; The cancel may have come before there was a child to tell.
    (when (call-cancelled? call) (stop child))
    (let-values ([(reason why) (wait-for-session child)])
      (let ([said (session-last-reply child)] [details (list (cons "session" (session-id child)))]
            [name (format "[To ask this agent more, call subagent again with again: \"~a\".]" (name-of child call))])
        (if (eq? reason 'done)
            (done (string-append (or said "") "\n\n" name) details)
            (failed
              (string-append (ending reason) (if why (string-append ": " why) ".")
                (if said (string-append "\nThe last it said:\n" said) "") "\n\n" name)
              details)))))

  (define (start call)
    (define model (call-argument call "model"))
    (define agent (call-argument call "agent"))
    (define again (call-argument call "again"))
    (define agents (map (lambda (a) (json-ref a "name")) (startable (call-session call))))
    (define (working-as child)
      (find (lambda (w) (equal? (json-ref w "session") (session-id child))) (session-works (call-session call))))
    (cond
      [(not (string? (call-argument call "task"))) (failed "task must be a string")]
      [(not (or (not model) (string? model))) (failed "model must be a string")]
      [(and agent (not (member agent agents)))
       (failed (format "There is no agent ~s that you can start. There are: ~{~a~^, ~}" agent agents))]
      [(and again agent) (failed "An agent that is asked again stays the agent it is, so leave out agent.")]
      [(and again (not (and (string? again) (earlier-agent call again))))
       (failed (format "This conversation has started no agent ~s." again))]
      [again
       (let ([child (earlier-agent call again)])
         ;; Of two calls that ask one agent, each is to get its own answer.
         (cond
           [(working-as child)
            => (lambda (w)
                 (failed (format "It is still at work, as ~a. Send it a message with work." (json-ref w "work"))))]
           [else
            (call-lock! call (session-id child))
            (intend! call '() child)
            (run call)]))]
      ;; Only a call that has begun is told of a cancel.
      [else (intend! call '()) (run call)]))

  (define subagent-tool
    (make-agent-tool "subagent"
      "Gives a task to another agent with a conversation of its own, and gives its last reply. Unless its description says otherwise, it knows only what the task says. With background you go on meanwhile, and are told when it is done."
      '(("type" . "object")
        ("properties"
          ("task" ("type" . "string") ("description" . "The task, with all that it needs to know"))
          ("agent" ("type" . "string") ("description" . "The agent to give it to, when one of those you know of fits"))
          ("model" ("type" . "string") ("description" . "Another model than this one's"))
          ("background" ("type" . "boolean") ("description" . "Whether to go on while it works"))
          ("again" ("type" . "string")
            ("description" . "To go on with an agent that has finished: the name that its result gave. It knows what it did")))
        ("required" . #("task")))
      start
      (lambda (call data)
        (if (or (call-argument call "again") (session-present? (child-session call))) (run call) 'not-started))
      (lambda (call data)
        (let ([again (call-argument call "again")]) (stop (if again (earlier-agent call again) (child-session call)))))
      ;; What the other agent does is judged where it does it.
      '(reads-only (touches (action . subagent) (names "agent"))))))
