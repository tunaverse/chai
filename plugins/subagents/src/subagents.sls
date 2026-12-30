#!chai
(plugin subagents)
(import (chai) (sessions) (sessions places) (sessions conditions) (models) (tools) (options))

(define %deepest 3)

(options:define-option model #f (lambda (v) (or (not v) (string? v)))
  "The model of an agent that is started without one, in place of its parent's, such as
\"anthropic/claude-haiku-5-5\".")
(options:define-option models #f (lambda (v) (or (not v) (and (list? v) (for-all string? v))))
  "The names of the models that agents may have, or #f for all that the vendors have.")

(define (%id call) (sessions:id (tools:call-session call)))

;; A vendor's provider is made, and kept, on the main thread.
(define (%on-main thunk)
  (let-values ([(how detail) (join-task (spawn-task (lambda (restore) (hold-raise thunk))))])
    (unless (eq? how 'returned) (errorf #f "the models were not looked up"))
    (held-value (car detail))))

;; Why the session S cannot start an agent with the model NAME, which GIVEN? says the call asked for, or #f.
(define (%refused-model s name given?)
  (%on-main
    (lambda ()
      (cond
        [(models)
         (and (not (member name (models)))
              (format "An agent may not use ~a. It may use: ~{~a~^, ~}." name (models)))]
        [(or (not given?) (equal? name (models:name-of s)) (models:known? name)) #f]
        [else (format "There is no model ~a. There are: ~{~a~^, ~}." name (models:choices))]))))

(define (%may-start? s)
  (and (< (sessions:about s "depth" 0) %deepest)
       (or (not (tools:allowed)) (and (member "subagent" (tools:allowed)) #t))))

(define (%choice s)
  (if (%may-start? s)
      (list (format "An agent that you start uses ~a, unless you name another as model. You may name: ~{~a~^, ~}."
              (or (model) "your model") (or (models) (models:choices))))
      '()))

;; An argument that is left out, which some models give as an empty text.
(define (%given call name)
  (let ([value (tools:argument call name)]) (and value (not (string=? value "")) value)))

(define (%task! call child)
  (sessions:send! child "subagents:task" "the parent" (tools:argument call "task"))
  (format "The agent ~a works on it. What it says at the end of a turn comes to you as a message, so end yours to \
           wait for it."
    child))

(define (%create! call child tools)
  (let* ([s (tools:call-session call)] [given (%given call "model")] [chosen (or given (model) (sessions:model s))]
         [effort (or (%given call "effort") (sessions:effort s))] [own (sessions:about s "folder")]
         [folder (let ([other (%given call "folder")]) (if other (full-path other own) own))])
    (cond
      [(%refused-model s (or chosen (models:name-of s)) given) => tools:failed]
      [(not (file-directory? folder)) (tools:failed (format "There is no folder ~a." folder))]
      [else
       (%on-main (lambda () (models:check-choice #f (%given call "effort"))))
       (sessions:create! child
         `(("parent" . ,(%id call)) ("folder" . ,folder)
           ("title" . ,(tools:argument call "title" ""))
           ("depth" . ,(+ 1 (sessions:about s "depth" 0))) ("call" . ,(tools:call-id call))
           ,@(if tools `(("tools" . ,(list->vector tools))) '())
           ,@(if chosen `(("model" . ,chosen)) '())
           ,@(if effort `(("effort" . ,effort)) '())))
       (%task! call child)])))

;; The child's name follows from the call's, and each message has a key, so what a call that was cut off had done is not
;; done twice when it runs again.
(define (%start call)
  (let* ([s (tools:call-session call)] [child (string-append (%id call) "-" (tools:call-id call))]
         [wanted (tools:argument call "tools")] [mine (tools:allowed)])
    (define names
      (cond
        [(not wanted) mine]
        [mine (filter (lambda (name) (member name mine)) (vector->list wanted))]
        [else (vector->list wanted)]))
    (cond
      ;; It was made before Chai ended, and what was allowed then may not be now.
      [(member child (sessions:children (%id call))) (%task! call child)]
      [(>= (sessions:about s "depth" 0) %deepest) (tools:failed "An agent this deep can start no other.")]
      [(and wanted (not (for-all string? (vector->list wanted))))
       (tools:failed "The argument tools has to be a list of names.")]
      [else (%create! call child names)])))

(define (%message call)
  (let* ([s (tools:call-session call)] [parent (sessions:about s "parent")] [to (tools:argument call "to")]
         [to-parent? (and parent (member to (list "parent" parent)))])
    (cond
      [(or to-parent? (member to (sessions:children (%id call))))
       (sessions:send! (if to-parent? parent to) (format "subagents:~a ~a" (%id call) (tools:call-id call))
         (if to-parent? (string-append "the agent " (%id call)) "the parent") (tools:argument call "text")
         (and to-parent? (sessions:about s "call")))
       "It was sent. An answer comes as a message, between two calls or once you have ended your turn."]
      [else (tools:failed (format "~a is neither your parent nor an agent of yours." to))])))

(define (%list call)
  (let ([children (sessions:children (%id call))])
    (if (null? children)
        "You have none."
        (format "~{~a~^\n~}"
          (map (lambda (id) (format "~a: ~a" id (if (sessions:expected? id) "at work" "at rest"))) children)))))

(define (%stop call)
  (let ([to (tools:argument call "agent")])
    (cond
      [(member to (sessions:children (%id call)))
       (sessions:stop! to (format "subagents:stop ~a ~a" (%id call) (tools:call-id call)) 'any)
       (format "~a was told to stop." to)]
      [else (tools:failed (format "~a is no agent of yours." to))])))

;; Saved together with the end of the turn, so that it is told once. An agent that waits for its own agents or commands
;; is not done: their news begins another turn, and the end of that one is told.
(define (%waits-for-agents next s)
  (or (next s) (exists sessions:expected? (sessions:children (sessions:id s)))))
(define (%tell-parent next s why waits?)
  (let ([parent (sessions:about s "parent")] [id (sessions:id s)] [said (sessions:last-text s)])
    (append (next s why waits?)
      (if (or (not parent) waits?)
          '()
          (list (sessions:message parent (format "subagents:~a end ~a" id (sessions:number s)) (string-append "the agent " id)
                  (if (string=? why "done")
                      said
                      (format "It ended before it was done: ~a. The last it said: ~a" why said))
                  (sessions:about s "call")
                  `(("outcome" . ,(cond [(string=? why "done") "done"] [(string=? why "stopped") "stopped"] [else "failed"])))))))))

(tools:add! "subagent" "Starts an agent that works on a task by itself, while you go on."
  '(("task" "string" "All that it needs to know") ("title" "string" "A few words" optional)
    ("tools" "array" "The names of the tools it gets; else yours" optional)
    ("model" "string" "The model it uses, as PROVIDER/ID" optional)
    ("effort" "string" "How hard it is to think: none, minimal, low, medium, high, xhigh or max; else as you" optional)
    ("folder" "string" "The folder it works in, whose instructions it gets; else yours" optional))
  %start %start #f)
(tools:add! "message" "Sends a message to an agent of yours, or to your parent."
  '(("to" "string" "The agent's name, or parent") ("text" "string" "The message"))
  %message %message #f)
(tools:add! "list_subagents" "Lists your agents, and whether they work." '() %list %list #f)
(tools:add! "stop_subagent" "Stops an agent of yours." '(("agent" "string" "Its name")) %stop %stop #f)
(advice-add! sessions:waits? %waits-for-agents)
(advice-add! sessions:ending-records %tell-parent)
(advice-add! models:system (lambda (next s) (append (next s) (%choice s))))
