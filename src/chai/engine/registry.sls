(library (chai engine registry)
  (export
    make-registry call-with-registry registry-owner-set! engine-here find-registered registered find-tool registered-tools
    find-provider find-agent registered-hooks registered-listeners default-settings
    registry-problem wrong-settings without-keys

    make-agent-tool agent-tool-name agent-tool-description agent-tool-parameters agent-tool-start
    agent-tool-settle agent-tool-cancel agent-tool-traits
    register-provider! register-tool! register-agent! register-prompt-section! register-hook!
    register-listener! register-method! set-default-settings! load-plugin
    make-hook hook-name hook-procedure hook-limit

    allow deny ask verdict? verdict-kind verdict-text

    make-outcome outcome? outcome-kind outcome-content outcome-details outcome-ends-turn?
    outcome-text ending-turn done failed not-run unknown

    make-session session? session-engine session-id session-folder

    make-call call-with-arguments call-id call-name call-arguments call-argument call-session call-folder
    call-environment call-work-folder make-services
    intend! call-lock! call-progress! ask-user! call-cancelled?)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine apart) (chai engine settings))

  (define-record-type entry (nongenerative) (sealed #t) (fields kind name value))

  ;; Its lists are never changed, only replaced, so whoever looks something
  ;; up needs no lock.
  (define-record-type registry (nongenerative) (sealed #t)
    (fields mutex
            (mutable entries)   ; latest first
            (mutable defaults)
            (mutable key-variables)    ; the environment's variables that hold a provider's key
            (mutable owner))           ; the engine that it is of, once that is open
    (protocol (lambda (new) (lambda () (new (make-mutex) '() '() '() #f)))))

  (define-syntax with-registry
    (syntax-rules ()
      [(_ registry body ...) (undisturbed (with-mutex (registry-mutex registry) body ...))]))

  ;; The registry that a plugin's code adds to. Threads take it from those
  ;; that start them.
  (define registry-here (make-thread-parameter #f))

  (define (call-with-registry registry thunk) (parameterize ([registry-here registry]) (thunk)))

  (define (open-registry who)
    (or (registry-here) (assertion-violation who "this is only for what Chai calls, such as a plugin")))

  (define (engine-here who)
    (or (registry-owner (open-registry who))
        (assertion-violation who "this cannot be done before Chai has started")))

  ;; Gives a procedure that takes it away again. Of two with one name the
  ;; later counts, until it is withdrawn.
  (define (register! who kind name value)
    (let ([registry (open-registry who)] [entry (make-entry kind name value)])
      (with-registry registry
        (registry-entries-set! registry (cons entry (registry-entries registry))))
      (lambda ()
        (with-registry registry
          (registry-entries-set! registry (remq entry (registry-entries registry)))))))

  (define (find-registered registry kind name)
    (let ([entry (find (lambda (e) (and (eq? (entry-kind e) kind) (equal? (entry-name e) name)))
                   (registry-entries registry))])
      (and entry (entry-value entry))))

  ;; (name . value) of each, in the order in which the names first came: what
  ;; replaces a section of the prompt takes its place there.
  (define (registered registry kind)
    (let loop ([rest (reverse (registry-entries registry))] [found '()])
      (cond
        [(null? rest) (reverse found)]
        [(not (eq? (entry-kind (car rest)) kind)) (loop (cdr rest) found)]
        [(assoc (entry-name (car rest)) found)
         => (lambda (old)
              (loop (cdr rest)
                (map (lambda (f) (if (eq? f old) (cons (car old) (entry-value (car rest))) f)) found)))]
        [else (loop (cdr rest) (cons (cons (entry-name (car rest)) (entry-value (car rest))) found))])))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-name who value)
    (check who "a name" (and (string? value) (not (string=? value ""))) value))
  (define (check-procedure who value) (check who "a procedure" (procedure? value) value))

  ;; start: the call to an outcome. settle: the call and what it gave intend!
  ;; to an outcome, or not-started; asked after a crash, and after an error
  ;; that came later than intend!. cancel: the same, to ask it to end. Both
  ;; may be #f. traits: what the tool says of itself, as a JSON object.
  (define-record-type (agent-tool new-agent-tool agent-tool?) (nongenerative) (sealed #t)
    (fields name description parameters start settle cancel traits))

  (define trait-names '(reads-only alone needs-user))

  (define make-agent-tool
    (case-lambda
      [(name description parameters start)
       (make-agent-tool name description parameters start #f #f)]
      [(name description parameters start settle)
       (make-agent-tool name description parameters start settle #f)]
      [(name description parameters start settle cancel)
       (make-agent-tool name description parameters start settle cancel '())]
      [(name description parameters start settle cancel traits)
       (check-procedure 'make-agent-tool start)
       (for-each
         (lambda (p) (check 'make-agent-tool "a procedure or #f" (or (not p) (procedure? p)) p))
         (list settle cancel))
       (check 'make-agent-tool (format "a list of some of ~s" trait-names)
         (and (list? traits) (for-all (lambda (t) (memq t trait-names)) traits)) traits)
       (let ([tool (make-tool name description parameters)])
         (new-agent-tool name description (tool-parameters tool) start settle cancel
           (map (lambda (t) (cons (symbol->string t) #t)) traits)))]))

  (define (register-tool! tool)
    (check 'register-tool! "made by make-agent-tool" (agent-tool? tool) tool)
    (register! 'register-tool! 'tool (agent-tool-name tool) tool))
  (define (find-tool registry name) (find-registered registry 'tool name))
  (define (registered-tools registry) (map cdr (registered registry 'tool)))

  (define (register-provider! name provider)
    (let ([registry (open-registry 'register-provider!)])
      (check-name 'register-provider! name)
      (check 'register-provider! "a provider" (provider? provider) provider)
      ;; Kept when another provider takes this one's place, as the variable
      ;; still holds a key.
      (let ([variable (provider-key-variable provider)])
        (when variable
          (with-registry registry
            (registry-key-variables-set! registry (cons variable (registry-key-variables registry))))))
      (register! 'register-provider! 'provider name provider)))
  (define (without-keys registry environment)
    (without-fields environment (registry-key-variables registry)))
  (define (find-provider registry name) (find-registered registry 'provider name))

  ;; FIELDS are as those of an agent's file, its text among them.
  (define (register-agent! name fields)
    (check-name 'register-agent! name)
    (let* ([json (settings->json fields)]
           [definition (and json (append (field "name" name) (without-fields json '("name"))))])
      (check 'register-agent! "a list of fields with their values" json fields)
      (cond [(agent-problem definition) => (lambda (problem) (assertion-violation 'register-agent! problem name))])
      (register! 'register-agent! 'agent name definition)))
  (define (find-agent registry name) (find-registered registry 'agent name))

  (define hook-points
    '(message context request call-arguments call result summary turn-end retry))
  (define events
    '(started closing session-created session-archived session-deleted settings-changed turn-begun
      turn-ended call-begun call-ended work-begun work-ended subagent-begun subagent-ended moved forked))

  ;; limit is in milliseconds.
  (define-record-type hook (nongenerative) (sealed #t) (fields name procedure limit))

  (define usual-seconds 10)

  (define (register-one-of! who kind points point name procedure seconds)
    (check who (format "one of ~s" points) (memq point points) point)
    (check-name who name)
    (check-procedure who procedure)
    (check who "a number of seconds" (and (real? seconds) (> seconds 0)) seconds)
    (register! who kind (cons point name) (make-hook name procedure (exact (ceiling (* 1000 seconds))))))
  (define (registered-at registry kind point)
    (map cdr (filter (lambda (e) (eq? (caar e) point)) (registered registry kind))))

  (define register-hook!
    (case-lambda
      [(point name procedure) (register-hook! point name procedure usual-seconds)]
      [(point name procedure seconds)
       (register-one-of! 'register-hook! 'hook hook-points point name procedure seconds)]))
  (define (registered-hooks registry point) (registered-at registry 'hook point))

  (define register-listener!
    (case-lambda
      [(event name procedure) (register-listener! event name procedure usual-seconds)]
      [(event name procedure seconds)
       (register-one-of! 'register-listener! 'listener events event name procedure seconds)]))
  (define (registered-listeners registry event) (registered-at registry 'listener event))

  (define (register-prompt-section! name procedure)
    (check-name 'register-prompt-section! name)
    (check-procedure 'register-prompt-section! procedure)
    (register! 'register-prompt-section! 'section name
      (make-hook name procedure (* 1000 usual-seconds))))

  ;; PROCEDURE gets a client's parameters, and what it gives is the result,
  ;; both JSON.
  (define (register-method! name procedure)
    (check-name 'register-method! name)
    (check-procedure 'register-method! procedure)
    (register! 'register-method! 'method name procedure))

  (define (set-default-settings! settings)
    (let ([registry (open-registry 'set-default-settings!)] [settings (settings->json settings)])
      (check 'set-default-settings! "a list of settings with their values" settings settings)
      (with-registry registry
        (registry-defaults-set! registry (replace-fields (registry-defaults registry) settings)))))
  (define (default-settings registry) (registry-defaults registry))

  ;; What is wrong with the defaults can be told only once every provider and
  ;; agent is there. #f when nothing is.
  (define (registry-problem registry) (wrong-settings registry (registry-defaults registry)))

  (define (wrong-settings registry settings)
    (settings-problem settings (lambda (name) (find-provider registry name))
      (lambda (name) (find-agent registry name))))

  ;; Each file has definitions of its own, so that two can use one name.
  (define (load-plugin path)
    (open-registry 'load-plugin)
    (check 'load-plugin "a path" (string? path) path)
    (let ([place (copy-environment (environment '(chezscheme) '(ai) '(chai plugin)) #t)])
      (load path (lambda (form) (eval form place)))))

  (define-record-type verdict (nongenerative) (sealed #t) (fields kind text))
  (define allow (make-verdict 'allow #f))
  (define (deny why)
    (check 'deny "a string" (string? why) why)
    (make-verdict 'deny why))
  (define (ask question)
    (check 'ask "a string" (string? question) question)
    (make-verdict 'ask question))

  ;; content is for the model: a string, or texts, images and documents.
  ;; details is a JSON object for clients, or #f.
  (define-record-type (outcome new-outcome outcome?) (nongenerative) (sealed #t)
    (fields kind content details ends-turn?))

  (define make-outcome
    (case-lambda
      [(kind content) (make-outcome kind content #f)]
      [(kind content details)
       ;; What cannot be saved must fail here, where the tool can be named.
       (user-message content)
       (check kind "a JSON object" (or (not details) (null? details) (pair? details)) details)
       (when details (json->string details))
       (new-outcome kind content details #f)]))

  ;; The model is not asked again after a result like this one.
  (define (ending-turn outcome)
    (new-outcome (outcome-kind outcome) (outcome-content outcome) (outcome-details outcome) #t))

  (define-syntax define-outcome
    (syntax-rules ()
      [(_ name)
       (define name
         (case-lambda
           [(content) (make-outcome 'name content)]
           [(content details) (make-outcome 'name content details)]))]))
  (define-outcome done)
  (define-outcome failed)
  (define-outcome not-run)
  (define-outcome unknown)

  (define (outcome-text outcome)
    (let ([content (outcome-content outcome)])
      (if (string? content)
          content
          (apply string-append (map text-content (filter text? content))))))

  (define-record-type session (nongenerative) (sealed #t) (fields engine id folder))

  (define-record-type services (nongenerative) (sealed #t)
    (fields intend lock progress ask cancelled? work-folder))

  (define-record-type call (nongenerative) (sealed #t)
    (fields id name arguments session environment services))

  (define (call-with-arguments call arguments)
    (make-call (call-id call) (call-name call) arguments (call-session call) (call-environment call)
      (call-services call)))
  (define (call-argument call name) (json-ref (call-arguments call) name))
  (define (call-folder call) (session-folder (call-session call)))
  (define (service call which . arguments) (apply (which (call-services call)) arguments))
  (define (call-work-folder call) (service call services-work-folder))
  (define (intend! call data) (service call services-intend data))
  (define (call-lock! call key)
    (check 'call-lock! "a string" (string? key) key)
    (service call services-lock key))
  (define (call-progress! call text)
    (check 'call-progress! "a string" (string? text) text)
    (service call services-progress text))
  ;; QUESTIONS is a string, and the answer one too; or a list of fields, each
  ;; an alist of name, text, kind (text, choice or choices) and choices, and
  ;; the answers are an alist by name.
  (define (ask-user! call questions)
    (define plain? (string? questions))
    (define fields
      (if plain?
          (vector (object (field "name" "answer") (field "text" questions) (field "kind" "text")))
          (json-value questions)))
    (check 'ask-user! "a question or a list of fields" (question-fields? fields) questions)
    (let ([answers (service call services-ask fields)])
      (if plain? (json-ref answers "answer") answers)))
  (define (question-fields? fields)
    (define (field? f)
      (and (pair? f) (string? (json-ref f "name")) (string? (json-ref f "text"))
           (member (json-ref f "kind") '("text" "choice" "choices"))
           (or (string=? (json-ref f "kind") "text") (vector? (json-ref f "choices")))))
    (and (vector? fields) (> (vector-length fields) 0) (for-all field? (vector->list fields))))
  (define (call-cancelled? call) (service call services-cancelled?)))
