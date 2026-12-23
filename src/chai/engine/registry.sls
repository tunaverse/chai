(library (chai engine registry)
  (export
    make-registry call-with-registry registry-owner-set! engine-here find-registered registered find-tool registered-tools
    find-provider find-agent registered-agents find-mode registered-modes registered-hooks registered-listeners
    registered-sources default-settings registry-layers registry-from registry-base registry-rules
    registry-problem wrong-settings checked-settings without-keys

    make-agent-tool agent-tool-name agent-tool-description agent-tool-parameters agent-tool-start
    agent-tool-settle agent-tool-cancel agent-tool-traits agent-tool-home touches-problem
    register-provider! register-tool! register-agent! change-agent! define-agent change-agent register-mode!
    register-rules! register-environment! register-source! registrations register-prompt-section! register-hook!
    register-listener! register-method! set-default-settings! load-plugin
    make-hook hook-name hook-procedure hook-limit hook-home

    allow allowed-by deny ask verdict? denial? verdict-kind verdict-text verdict-details

    make-outcome outcome? outcome-kind outcome-content outcome-details outcome-ends-turn?
    outcome-text ending-turn done failed not-run unknown

    make-session session? session-engine session-id session-folder session-own

    make-call call-with-arguments call-id call-name call-arguments call-argument call-session call-folder
    call-environment call-work-folder call-trait wrapped-command in-environments make-services services-to-end
    intend! call-lock! call-progress! ask-user! ask-parent! question-fields call-cancelled? call-background!
    call-in-background? call-tool! call-step!)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine apart) (chai engine settings))

  (define-record-type entry (nongenerative) (sealed #t) (fields kind name value))

  ;; Its lists are never changed, only replaced, so whoever looks something
  ;; up needs no lock.
  (define-record-type registry (nongenerative) (sealed #t)
    (fields mutex
            from                ; whose it is, for whoever meets a rule of it, or #f
            base                ; the folder where relative paths in its rules begin, or #f
            over                ; the registries that this one counts before, the nearest first
            (mutable entries)   ; latest first
            (mutable defaults)
            (mutable rules)     ; those of its default settings
            (mutable key-variables)    ; the environment's variables that hold a provider's key
            (mutable owner))           ; the engine that it is of, once that is open
    (protocol
      (lambda (new)
        (case-lambda
          [() (new (make-mutex) #f #f '() '() '() '#() '() #f)]
          [(from base over owner) (new (make-mutex) from base over '() '() '#() '() owner)]))))

  ;; It and those it counts before, the nearest first.
  (define (registry-layers registry)
    (cons registry (apply append (map registry-layers (registry-over registry)))))
  (define (all-entries registry) (apply append (map registry-entries (registry-layers registry))))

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
                   (all-entries registry))])
      (and entry (entry-value entry))))

  ;; (name . value) of each, in the order in which the names first came: what
  ;; replaces a section of the prompt takes its place there.
  (define (registered registry kind)
    (let loop ([rest (reverse (all-entries registry))] [found '()])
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
  ;; may be #f. traits: what the tool says of itself, as a JSON object. home:
  ;; the registry that it is in, or #f.
  (define-record-type (agent-tool new-agent-tool agent-tool?) (nongenerative) (sealed #t)
    (fields name description parameters start settle cancel traits home))

  (define trait-names '(reads-only alone needs-user))

  ;; What a call of a tool touches is an action and the arguments that say on
  ;; what: paths, commands, or other names.
  (define touch-kinds '("paths" "commands" "names"))
  (define (touches-problem touches)
    (define (text? x) (and (string? x) (not (string=? x ""))))
    (cond
      [(not (and (pair? touches) (list? touches) (for-all pair? touches) (text? (json-ref touches "action"))))
       "touches must name an action"]
      [(find (lambda (e) (not (or (equal? (car e) "action") (member (car e) touch-kinds)))) touches)
       => (lambda (e) (format "touches has no field ~a" (car e)))]
      [(for-all (lambda (e) (or (equal? (car e) "action") (and (vector? (cdr e)) (for-all text? (vector->list (cdr e))))))
         touches)
       #f]
      [else "touches must give lists of arguments' names"]))
  (define (touches->json touches)
    (map (lambda (e)
           (let ([name (json-value (car e))])
             (cons name
               (if (string=? name "action") (json-value (cdr e)) (json-value (if (list? (cdr e)) (list->vector (cdr e)) (cdr e)))))))
         touches))
  (define (trait->json trait)
    (if (symbol? trait) (cons (symbol->string trait) #t) (cons "touches" (touches->json (cdr trait)))))
  (define (trait? t)
    (or (memq t trait-names)
        (and (pair? t) (eq? (car t) 'touches) (list? (cdr t)) (for-all pair? (cdr t))
             (not (touches-problem (touches->json (cdr t)))))))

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
       (check 'make-agent-tool (format "a list of some of ~s, and touches with an action" trait-names)
         (and (list? traits) (for-all trait? traits)) traits)
       (let ([tool (make-tool name description parameters)])
         (new-agent-tool name description (tool-parameters tool) start settle cancel (map trait->json traits)
           #f))]))

  (define (register-tool! tool)
    (check 'register-tool! "made by make-agent-tool" (agent-tool? tool) tool)
    (register! 'register-tool! 'tool (agent-tool-name tool)
      (new-agent-tool (agent-tool-name tool) (agent-tool-description tool) (agent-tool-parameters tool)
        (agent-tool-start tool) (agent-tool-settle tool) (agent-tool-cancel tool) (agent-tool-traits tool)
        (open-registry 'register-tool!))))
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
    (without-fields environment (apply append (map registry-key-variables (registry-layers registry)))))
  (define (find-provider registry name) (find-registered registry 'provider name))

  (define (checked-fields who name fields problem-of)
    (check-name who name)
    (let* ([json (settings->json fields)]
           [definition (and json (append (field "name" name) (without-fields json '("name"))))])
      (check who "a list of fields with their values" json fields)
      (cond [(problem-of definition) => (lambda (problem) (assertion-violation who problem name))])
      definition))

  ;; FIELDS are as those of an agent's file, its text among them. One that
  ;; cannot be used has a problem, which says why.
  (define (register-agent! name fields)
    (register! 'register-agent! 'agent name (checked-fields 'register-agent! name fields agent-problem)))
  ;; Whoever defined it, and whether that comes before or after.
  (define (change-agent! name fields)
    (let ([changes (without-fields (checked-fields 'change-agent! name fields agent-problem) '("name"))])
      (register! 'change-agent! 'agent-change (gensym) (cons name changes))))
  (define-syntax define-agent
    (syntax-rules () [(_ name [field value] ...) (register-agent! name (list (cons 'field value) ...))]))
  (define-syntax change-agent
    (syntax-rules () [(_ name [field value] ...) (change-agent! name (list (cons 'field value) ...))]))
  (define (changed-agent registry definition)
    (fold-left
      (lambda (definition change)
        (if (equal? (cadr change) (json-ref definition "name"))
            (remp (lambda (f) (memq (cdr f) '(#f null))) (replace-fields definition (cddr change)))
            definition))
      definition (registered registry 'agent-change)))
  (define (find-agent registry name)
    (let ([found (find-registered registry 'agent name)]) (and found (changed-agent registry found))))
  (define (registered-agents registry)
    (map (lambda (a) (changed-agent registry (cdr a))) (registered registry 'agent)))

  ;; FIELDS: description, rules, and without-tools, the names of the tools
  ;; that it leaves out.
  (define (register-mode! name fields)
    (let ([mode (checked-fields 'register-mode! name fields mode-problem)])
      (register! 'register-mode! 'mode name (if (assoc "rules" mode) mode (append mode (field "rules" '#()))))))
  (define (find-mode registry name) (find-registered registry 'mode name))
  (define (registered-modes registry) (map cdr (registered registry 'mode)))

  ;; Each is (ACTION EFFECT) or (ACTION PATTERN EFFECT). They count where the
  ;; user has none that matches.
  (define (register-rules! name rules)
    (check-name 'register-rules! name)
    (let ([json (settings->json (list (cons 'rules rules)))])
      (check 'register-rules! "a list of rules" (not (settings-problem json values values values)) rules)
      (register! 'register-rules! 'rules name (json-ref json "rules"))))

  ;; PROCEDURE gets a call and the program with its arguments that the call is
  ;; about to run, a list of strings, and gives those to run in their place.
  (define (register-environment! name procedure)
    (check-name 'register-environment! name)
    (check-procedure 'register-environment! procedure)
    (register! 'register-environment! 'environment name procedure))

  ;; What a source gives, what THUNK registers. It counts only where the
  ;; source gives it. FROM says whose it is, and relative paths in its rules
  ;; begin at FOLDER, or at a session's own when it is #f.
  (define (registrations from folder thunk)
    (check 'registrations "a string" (string? from) from)
    (let ([new (make-registry from folder '() (registry-owner (open-registry 'registrations)))])
      (call-with-registry new thunk)
      new))
  ;; PROCEDURE gets a session's folder, and gives the registrations that count
  ;; for sessions there, the nearest first. It is asked whenever something is
  ;; looked up, so it must be quick; when it raises, the session stops.
  (define (register-source! name procedure)
    (check-name 'register-source! name)
    (check-procedure 'register-source! procedure)
    (register! 'register-source! 'source name procedure))
  (define (registered-sources registry) (map cdr (registered registry 'source)))

  (define hook-points
    '(message context tools request call-arguments call answer result summary turn-end retry))
  (define events
    '(started closing session-created session-opened session-archived session-deleted settings-changed turn-begun
      turn-ended call-begun call-ended work-begun work-ended subagent-begun subagent-ended moved forked))

  ;; limit is in milliseconds. home is the registry that it is in.
  (define-record-type hook (nongenerative) (sealed #t)
    (fields name procedure limit home)
    (protocol
      (lambda (new) (lambda (name procedure limit) (new name procedure limit (open-registry 'make-hook))))))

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
    (register! 'register-method! 'method name (make-hook name procedure method-patience)))
  (define method-patience 60000)

  ;; Rules are kept apart: they hold as they are now, also for a session that
  ;; has the other settings since it began, and beside those of others.
  (define (set-default-settings! settings)
    (let ([registry (open-registry 'set-default-settings!)] [settings (settings->json settings)])
      (check 'set-default-settings! "a list of settings with their values" settings settings)
      (with-registry registry
        (when (assoc "rules" settings) (registry-rules-set! registry (or (json-ref settings "rules") '#())))
        (registry-defaults-set! registry
          (replace-fields (registry-defaults registry) (without-fields settings '("rules")))))))
  (define (default-settings registry)
    (fold-left (lambda (settings layer) (replace-fields settings (registry-defaults layer))) '()
      (reverse (registry-layers registry))))

  ;; What is wrong with the defaults can be told only once every provider and
  ;; agent is there. #f when nothing is.
  (define (registry-problem registry)
    (wrong-settings registry (append (default-settings registry) (field "rules" (registry-rules registry)))))

  (define (wrong-settings registry settings)
    (settings-problem settings (lambda (name) (find-provider registry name))
      (lambda (name) (find-agent registry name)) (lambda (name) (find-mode registry name))))

  ;; As they are saved.
  (define (checked-settings who registry settings)
    (let ([json (settings->json settings)])
      (check who "a list of settings with their values" json settings)
      (let ([problem (wrong-settings registry json)])
        (when problem (assertion-violation who problem)))
      json))

  (define compiled-mark '#vu8(0 0 0 0 99 104 101 122))
  (define (compiled? bytes)
    (and (>= (bytevector-length bytes) 8)
         (let loop ([i 0])
           (or (= i 8) (and (= (bytevector-u8-ref bytes i) (bytevector-u8-ref compiled-mark i)) (loop (+ i 1)))))))

  ;; What is run is what CHECK saw.
  (define (checked-bytes path check)
    (let* ([read (call-with-port (open-file-input-port path) get-bytevector-all)] [bytes (if (eof-object? read) (bytevector) read)])
      (check path bytes)
      bytes))
  (define (forms-in path bytes)
    (let ([file (make-source-file-descriptor path (open-bytevector-input-port bytes))]
          [in (open-bytevector-input-port bytes (native-transcoder))])
      (let loop ([at 0] [forms '()])
        (let-values ([(form at) (get-datum/annotations in file at)])
          (if (eof-object? form) (reverse forms) (loop at (cons form forms)))))))

  ;; CHECK gets the path and the bytes of this file, and of each that it loads
  ;; or includes, whenever that is, before they are run, and raises when they
  ;; may not be. Each file has definitions of its own, so that two can use one
  ;; name.
  (define load-plugin
    (case-lambda
      [(path) (load-plugin path (lambda (path bytes) (void)))]
      [(path check)
       (open-registry 'load-plugin)
       (check-procedure 'load-plugin check)
       (load-file 'load-plugin path check)]))
  (define (load-file who path check)
    (check-path who path)
    (let ([place (copy-environment (environment '(chezscheme) '(ai) '(chai plugin)) #t)])
      (define (run! path)
        (with-source-path who path
          (lambda (path)
            (let ([bytes (checked-bytes path check)])
              (if (compiled? bytes)
                  (load-compiled-from-port (open-bytevector-input-port bytes))
                  (for-each (lambda (form) (eval form place)) (forms-in path bytes)))))))
      (define (included name)
        (with-source-path 'include name (lambda (path) (forms-in path (checked-bytes path check)))))
      (define-top-level-value 'load
        (case-lambda [(path) (check-path 'load path) (run! path)] [(path eval) (checked-bytes path check) (load path eval)])
        place)
      (define-top-level-value 'load-plugin
        (case-lambda
          [(path) (load-plugin path check)]
          [(path more) (load-plugin path (lambda (path bytes) (check path bytes) (more path bytes)))])
        place)
      (eval
        `(define-syntax include
           (lambda (x)
             (syntax-case x ()
               [(k name)
                (string? (syntax->datum #'name))
                (with-syntax ([(form ...) (map (lambda (form) (datum->syntax #'k form)) (',included (syntax->datum #'name)))])
                  #'(begin form ...))])))
        place)
      (run! path)))
  (define (check-path who path) (check who "a path" (string? path) path))

  ;; details is a JSON object, for the record.
  (define-record-type verdict (nongenerative) (sealed #t) (fields kind text details))
  (define allow (make-verdict 'allow #f '()))
  (define (allowed-by rule) (make-verdict 'allow #f (field "rule" rule)))
  (define (deny why)
    (check 'deny "a string" (string? why) why)
    (make-verdict 'deny why '()))
  (define (denial? x) (and (verdict? x) (eq? (verdict-kind x) 'deny)))
  ;; DETAILS: action, resources and patterns, which are what an answer for the
  ;; session would let through; rule, the one that asked; and proposed, what
  ;; an answer for always would write.
  (define ask
    (case-lambda
      [(question) (ask question '())]
      [(question details)
       (check 'ask "a string" (string? question) question)
       (let ([json (json-value details)])
         (check 'ask "a list of details with their values"
           (and (list? json)
                (for-all
                  (lambda (e) (and (pair? e) (member (car e) '("action" "resources" "patterns" "rule" "proposed"))))
                  json))
           details)
         (make-verdict 'ask question json))]))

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

  ;; own: the settings of the message for whose sake it is looked at, which hold
  ;; for the work that this message began though its turn has ended.
  (define-record-type session (nongenerative) (sealed #t)
    (fields engine id folder own)
    (protocol
      (lambda (new)
        (case-lambda [(engine id folder) (new engine id folder '())] [(engine id folder own) (new engine id folder own)]))))

  (define-record-type services (nongenerative) (sealed #t)
    (fields intend lock progress ask cancelled? work-folder wrap background in-background? run step))
  ;; Of a call whose tool only has to end what it began.
  (define (services-to-end work-folder)
    (define (none . arguments) (void))
    (define (yes) #t)
    (make-services none none none none yes work-folder none none none none none))

  (define-record-type call (nongenerative) (sealed #t)
    (fields id name arguments session environment traits services))

  (define (call-with-arguments call arguments)
    (make-call (call-id call) (call-name call) arguments (call-session call) (call-environment call)
      (call-traits call) (call-services call)))
  ;; What the call's tool says of itself, or #f.
  (define (call-trait call name) (json-ref (call-traits call) (symbol->string name)))
  (define (in-environments registry call words)
    (fold-left
      (lambda (words environment)
        (let ([new ((cdr environment) call words)])
          (check (string->symbol (car environment)) "a list of strings"
            (and (pair? new) (list? new) (for-all string? new)) new)
          new))
      words (registered registry 'environment)))
  (define (call-argument call name) (json-ref (call-arguments call) name))
  (define (call-folder call) (session-folder (call-session call)))
  (define (service call which . arguments) (apply (which (call-services call)) arguments))
  (define (call-work-folder call) (service call services-work-folder))
  ;; What a tool is to run where it would run WORDS, a program and its
  ;; arguments, once each registered environment has had its say.
  (define (wrapped-command call words) (service call services-wrap call words))
  ;; CHILD is the session that does the call's work, when it is not that of
  ;; create-child-session!.
  (define intend!
    (case-lambda
      [(call data) (service call services-intend data #f)]
      [(call data child)
       (check 'intend! "a session" (session? child) child)
       (service call services-intend data (session-id child))]))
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
    (let ([answers (service call services-ask (question-fields 'ask-user! questions) #f)])
      (if (string? questions) (json-ref answers "answer") answers)))
  ;; Asks the agent whose call began this session, and gives what it says.
  ;; That call goes to the background first, or nobody could answer.
  (define (ask-parent! call question)
    (check 'ask-parent! "a string" (string? question) question)
    (json-ref (service call services-ask (question-fields 'ask-parent! question) #t) "answer"))
  ;; Gives the call its result, which says that its work goes on, and gives
  ;; the name of that; or #f when it cannot: before intend!, once the turn is
  ;; cancelled, and for a call that another call made. What the tool gives in
  ;; the end is told to the model then.
  (define (call-background! call) (service call services-background))
  (define (call-in-background? call) (service call services-in-background?))
  ;; Has another tool of the session run, as if the model had called it, and
  ;; gives its outcome. ARGUMENTS is an alist.
  (define (call-tool! call name arguments)
    (check-name 'call-tool! name)
    (let ([arguments (json-value arguments)])
      (check 'call-tool! "a list of arguments with their values" (or (null? arguments) (pair? arguments)) arguments)
      (service call services-run name arguments)))
  ;; Raises when the call has begun a step of this NAME since it was run, as
  ;; what the one gave would be taken for what the other did.
  (define (call-step! call name) (service call services-step name))
  (define (question-fields who questions)
    (let ([fields
           (if (string? questions)
               (vector (object (field "name" "answer") (field "text" questions) (field "kind" "text")))
               (json-value questions))])
      (check who "a question or a list of fields" (question-fields? fields) questions)
      fields))
  (define (question-fields? fields)
    (define (field? f)
      (and (pair? f) (string? (json-ref f "name")) (string? (json-ref f "text"))
           (member (json-ref f "kind") '("text" "choice" "choices"))
           (or (string=? (json-ref f "kind") "text") (vector? (json-ref f "choices")))))
    (and (vector? fields) (> (vector-length fields) 0) (for-all field? (vector->list fields))))
  (define (call-cancelled? call) (service call services-cancelled?)))
