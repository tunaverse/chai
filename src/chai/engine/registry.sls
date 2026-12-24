(library (chai engine registry)
  (export
    make-registry call-with-registry call-as-plugin registry-owner-set! engine-here plugin-name-here project-folder-here
    find-registered registered
    run-plugin! plugin-patience registered-plugins failed-plugins some-failed? plugin-name plugin-from plugin-state plugin-problem undone-with-plugin!
    find-tool registered-tools
    find-provider offered-models find-account registered-accounts account-sign-in account-sign-out account-list find-agent registered-agents find-mode registered-modes registered-hooks registered-listeners
    registered-sources default-settings configured-settings default-agent registry-layers registry-from registry-base default-rules
    check-defaults! wrong-settings wrong-message-settings session-settings-only checked-settings without-keys

    make-agent-tool agent-tool-name agent-tool-description agent-tool-parameters agent-tool-start
    agent-tool-settle agent-tool-cancel agent-tool-traits agent-tool-home touches-problem
    register-provider! register-account! register-tool! register-agent! change-agent! define-agent change-agent register-mode!
    register-rules! register-environment! register-source! registrations register-prompt-section! register-hook!
    register-listener! register-method! register-setting! set-default-settings! load-code without-plugin
    make-hook hook-name hook-procedure hook-limit hook-home hook-owner

    allow allowed-by deny ask verdict? denial? verdict-kind verdict-text verdict-details

    make-outcome outcome? outcome-kind outcome-content outcome-details outcome-ends-turn?
    outcome-text ending-turn done failed not-run unknown

    make-session session? session-engine session-id session-folder session-own

    make-call call-with-arguments call-id call-name call-arguments call-argument call-session call-folder
    call-environment call-work-folder call-trait wrapped-command in-environments make-services services-to-end
    intend! call-lock! call-progress! ask-user! ask-parent! question-fields call-cancelled? call-background!
    call-in-background? call-tool! call-step!)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine errors) (chai engine apart) (chai engine settings)
    (only (chai engine rpc) own-methods))

  (define-record-type entry (nongenerative) (sealed #t) (fields kind name value plugin))

  ;; What a plugin registers is its own, and goes with it. Each registry also
  ;; has one for the code that it was made for: init.ss, or what a source
  ;; brings.
  (define-record-type plugin (nongenerative) (sealed #t)
    (fields registry name
            from               ; the path or the address of its code; #f for one that comes with Chai
            loader             ; the plugin whose code loaded it, or #f
            (mutable check)    ; is shown its code before that is run
            (mutable state)    ; on, off or failed
            (mutable problem)))   ; why it failed, or #f

  ;; Its lists are never changed, only replaced, so whoever looks something
  ;; up needs no lock.
  (define-record-type registry (nongenerative) (sealed #t)
    (fields mutex
            from                ; whose it is, for whoever meets a rule of it, or #f for the user's
            base                ; the folder where relative paths in its rules begin, or #f
            over                ; the registries that this one counts before, the nearest first
            maker               ; the plugin whose source gives it, or #f
            (mutable entries)   ; latest first
            (mutable plugins)   ; without its own, latest first
            (mutable own)
            (mutable key-variables)    ; the environment's variables that hold a provider's key
            (mutable owner))           ; the engine that it is of, once that is open
    (protocol
      (lambda (new)
        (define make
          (case-lambda
            [() (make #f #f '() #f #f)]
            [(from base over maker owner)
             (let ([registry (new (make-mutex) from base over maker '() '() #f '() owner)])
               (registry-own-set! registry (make-plugin registry (or from "init.ss") #f #f (lambda (path bytes) (void)) 'on #f))
               registry)]))
        make)))

  ;; The one beside which it is to count, or #f.
  (define (registry-outer registry)
    (let ([maker (registry-maker registry)]) (and maker (plugin-registry maker))))
  ;; It and those it counts before, the nearest first.
  (define (registry-layers registry)
    (cons registry (apply append (map registry-layers (registry-over registry)))))
  (define (all-entries registry) (apply append (map registry-entries (registry-layers registry))))

  (define-syntax with-registry
    (syntax-rules ()
      [(_ registry body ...) (undisturbed (with-mutex (registry-mutex registry) body ...))]))

  ;; The plugin whose code runs. Threads take it from those that start them.
  (define plugin-here (make-thread-parameter #f))

  (define (call-as-plugin plugin thunk) (parameterize ([plugin-here plugin]) (thunk)))
  (define (call-with-registry registry thunk) (call-as-plugin (registry-own registry) thunk))

  (define (here who)
    (or (plugin-here) (assertion-violation who "this is only for what Chai calls, such as a plugin")))
  (define (plugin-name-here) (and (plugin-here) (plugin-name (plugin-here))))

  ;; The folder of the project whose code runs, or #f.
  (define (project-folder-here)
    (let ([plugin (plugin-here)])
      (and plugin (registry-from (plugin-registry plugin)) (registry-base (plugin-registry plugin)))))

  (define (engine-here who)
    (or (registry-owner (plugin-registry (here who)))
        (assertion-violation who "this cannot be done before Chai has started")))

  (define (own? plugin) (not (plugin-loader plugin)))
  ;; Whether the user wrote what PLUGIN registers: in his init.ss, or in what
  ;; Chai's own plugins read for him, his agents' files and the projects that he
  ;; trusts.
  (define (of-the-user? plugin)
    (define maker (registry-maker (plugin-registry plugin)))
    (and (own? plugin)
         (or (not maker) (of-the-user? maker) (and (not (own? maker)) (not (plugin-from maker))))))
  (define (described plugin)
    (if (own? plugin) (plugin-name plugin) (format "the plugin ~s" (plugin-name plugin))))

  ;; Of these, whoever looks one up by its name gets the nearest. All others
  ;; count, whatever others are named.
  (define looked-up '(tool provider account agent mode section method setting))

  ;; What another plugin has that ENTRY would take the place of, or #f. Only an
  ;; agent can be meant to: one of a project counts there before the user's.
  (define (taken registry entry)
    (define kind (entry-kind entry))
    (define (in registry)
      (find
        (lambda (e)
          (and (eq? (entry-kind e) kind) (equal? (entry-name e) (entry-name entry))
               (not (eq? (entry-plugin e) (entry-plugin entry)))))
        (registry-entries registry)))
    (define outer (registry-outer registry))
    (or (in registry)
        (and outer (memq kind looked-up) (not (eq? kind 'agent)) (exists in (registry-layers outer)))))
  (define (check-free who registry entry)
    (define other (taken registry entry))
    (define name (entry-name entry))
    (when other
      (error who
        (string-append
          (if (pair? name)
              (format "there is already a ~a of ~a named ~s" (entry-kind entry) (car name) (cdr name))
              (format "there is already a ~a named ~s" (entry-kind entry) name))
          (format ", of ~a" (described (entry-plugin other)))
          (if (eq? (entry-kind entry) 'agent) ". change-agent changes it" "")))))

  ;; Gives a procedure that takes it away again. Of two that one plugin gives
  ;; one name the later counts, until it is withdrawn.
  (define (register! who kind name value)
    (let* ([plugin (here who)] [registry (plugin-registry plugin)] [entry (make-entry kind name value plugin)])
      (with-registry registry
        ;; A thread of it can still run.
        (unless (eq? (plugin-state plugin) 'on)
          (error who (format "~a was taken back, and can register nothing" (described plugin))))
        (check-free who registry entry)
        (registry-entries-set! registry (cons entry (registry-entries registry))))
      (lambda ()
        (with-registry registry
          (registry-entries-set! registry (remq entry (registry-entries registry)))))))

  ;; UNDO is called when the plugin is taken back, or by what this gives, if that
  ;; comes first.
  (define (undone-with-plugin! who undo)
    (let ([withdraw! (register! who 'undo (gensym) undo)]) (lambda () (withdraw!) (undo))))

  ;; With what it loaded.
  (define (take-back! plugin state problem)
    (define registry (plugin-registry plugin))
    (define (of-it? p) (and p (or (eq? p plugin) (of-it? (plugin-loader p)))))
    (define gone
      (with-registry registry
        (let-values ([(gone left) (partition (lambda (e) (of-it? (entry-plugin e))) (registry-entries registry))])
          (for-each
            (lambda (p) (when (and (of-it? p) (eq? (plugin-state p) 'on)) (plugin-state-set! p 'off)))
            (registry-plugins registry))
          (plugin-problem-set! plugin problem)
          (plugin-state-set! plugin state)
          (registry-entries-set! registry left)
          gone)))
    (for-each (lambda (e) (when (eq? (entry-kind e) 'undo) ((entry-value e)))) gone))

  ;; How long a plugin may take to load, in milliseconds.
  (define plugin-patience (make-parameter 120000))

  ;; Runs THUNK as the plugin NAME, whose code is FROM. When it raises, or takes
  ;; too long, all that it registered is taken back, and only a list says that
  ;; it was there; but one that is REQUIRED? then has whoever loads it fail too,
  ;; as has any of a project, where nobody would miss what it was to forbid.
  (define (run-plugin! name from required? thunk)
    (define loader (here 'load-plugin))
    (define registry (plugin-registry loader))
    (define plugin (make-plugin registry name from loader (plugin-check loader) 'on #f))
    (define (check-name)
      (when (exists
              (lambda (p) (and (string=? (plugin-name p) name) (not (eq? p plugin)) (eq? (plugin-state p) 'on)))
              (registry-plugins registry))
        (error #f (format "there is already a plugin named ~s. In init.ss, (without-plugin ~s) before this turns it off" name name))))
    (with-registry registry
      (registry-plugins-set! registry
        (cons plugin
          (remp (lambda (p) (and (string=? (plugin-name p) name) (eq? (plugin-state p) 'off))) (registry-plugins registry)))))
    (guard (c [#t
               (take-back! plugin 'failed (condition-text c))
               (when (or required? (registry-from registry))
                 (error #f (format "~a, which is required, did not load: ~a" (described plugin) (condition-text c))))])
      (check-name)
      (let ([result (run-apart (plugin-patience) (lambda () #f) (lambda () (call-as-plugin plugin thunk)))])
        (case (ending-how result)
          [(raised) (raise (ending-value result))]
          [(left) (error #f (format "it did not load within ~a s" (/ (plugin-patience) 1000.0)))])))
    (void))

  (define (registered-plugins registry) (reverse (registry-plugins registry)))
  (define (failed-plugins registry)
    (filter (lambda (p) (eq? (plugin-state p) 'failed)) (registered-plugins registry)))

  ;; Turns off a plugin that was loaded before.
  (define (without-plugin name)
    (define who 'without-plugin)
    (define plugin (here who))
    (define registry (plugin-registry plugin))
    (check-name who name)
    (unless (and (own? plugin) (not (registry-from registry)))
      (error who "only init.ss, and what it reads with load, can turn a plugin off"))
    (let ([found
           (find (lambda (p) (and (string=? (plugin-name p) name) (not (eq? (plugin-state p) 'off)))) (registry-plugins registry))])
      (unless found (error who (format "there is no plugin named ~s before this" name)))
      (take-back! found 'off #f)))

  (define (find-entry registry kind name)
    (find (lambda (e) (and (eq? (entry-kind e) kind) (equal? (entry-name e) name))) (all-entries registry)))
  (define (find-registered registry kind name)
    (let ([entry (find-entry registry kind name)]) (and entry (entry-value entry))))

  ;; (name . value) of each that counts, in the order in which they first came:
  ;; what replaces a section of the prompt takes its place there.
  (define (registered registry kind)
    (define (replaces? e old)
      (and (equal? (entry-name e) (entry-name old))
           (or (memq kind looked-up) (eq? (entry-plugin e) (entry-plugin old)))))
    (let loop ([rest (filter (lambda (e) (eq? (entry-kind e) kind)) (reverse (all-entries registry)))] [found '()])
      (cond
        [(null? rest) (map (lambda (e) (cons (entry-name e) (entry-value e))) (reverse found))]
        [(find (lambda (old) (replaces? (car rest) old)) found)
         => (lambda (old) (loop (cdr rest) (map (lambda (e) (if (eq? e old) (car rest) e)) found)))]
        [else (loop (cdr rest) (cons (car rest) found))])))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-name who value)
    (check who "a name" (and (string? value) (not (string=? value ""))) value))
  (define (check-procedure who value) (check who "a procedure" (procedure? value) value))

  ;; start: the call to an outcome. settle: the call and what it gave intend!
  ;; to an outcome, or not-started; asked after a crash, and after an error
  ;; that came later than intend!. cancel: the same, to ask it to end. Both
  ;; may be #f. traits: what the tool says of itself, as a JSON object. home:
  ;; the plugin that registered it, or #f.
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
        (here 'register-tool!))))
  (define (find-tool registry name) (find-registered registry 'tool name))
  (define (registered-tools registry) (map cdr (registered registry 'tool)))

  ;; MODELS are those that it has, each a list of name, window and efforts with
  ;; their values, and #f when chez-ai's own table knows them.
  (define register-provider!
    (case-lambda
      [(name provider) (register-provider! name provider #f)]
      [(name provider models)
       (define who 'register-provider!)
       (define registry (plugin-registry (here who)))
       (define json (and models (json-value models)))
       (check-name who name)
       (check who "a provider" (provider? provider) provider)
       (cond [(and json (models-problem json)) => (lambda (problem) (assertion-violation who problem models))])
       ;; Kept when another provider takes this one's place, as the variable
       ;; still holds a key.
       (let ([variable (provider-key-variable provider)])
         (when variable
           (with-registry registry
             (registry-key-variables-set! registry (cons variable (registry-key-variables registry))))))
       (register! who 'provider name (cons provider json))]))
  (define (without-keys registry environment)
    (without-fields environment (apply append (map registry-key-variables (registry-layers registry)))))
  (define (find-provider registry name)
    (let ([found (find-registered registry 'provider name)]) (and found (car found))))
  ;; What its plugin says of its models, or #f.
  (define (offered-models registry name)
    (let ([found (find-registered registry 'provider name)]) (and found (cdr found) (items (cdr found)))))

  (define-record-type account (nongenerative) (sealed #t) (fields sign-in sign-out list))
  ;; What can be signed in to. SIGN-IN gets a sign-in, waits for its user, and
  ;; gives the name of the account, or #f when there can be only one. SIGN-OUT
  ;; gets such a name. ACCOUNTS gives those that are signed in to, each a
  ;; name or a list of name, description and problem with their values.
  (define (register-account! name sign-in sign-out accounts)
    (define who 'register-account!)
    (check-name who name)
    (for-each (lambda (p) (check-procedure who p)) (list sign-in sign-out accounts))
    (register! who 'account name
      (make-account (make-hook name sign-in sign-in-patience) (make-hook name sign-out method-patience)
        (make-hook name accounts (* 1000 usual-seconds)))))
  ;; As long as the codes that vendors have a user type last.
  (define sign-in-patience 900000)
  (define (find-account registry name) (find-registered registry 'account name))
  (define (registered-accounts registry) (registered registry 'account))

  (define (checked-fields who name fields problem-of)
    (check-name who name)
    (let* ([json (settings->json fields)]
           [definition (and json (append (field "name" name) (without-fields json '("name"))))])
      (check who "a list of fields with their values" json fields)
      (cond [(problem-of definition) => (lambda (problem) (assertion-violation who problem name))])
      definition))

  (define (declared-settings registry)
    (define outer (registry-outer registry))
    (append (map cdr (registered registry 'setting)) (if outer (declared-settings outer) '())))
  (define (some-failed? registry)
    (define outer (registry-outer registry))
    (or (exists (lambda (layer) (pair? (failed-plugins layer))) (registry-layers registry))
        (and outer (some-failed? outer))))

  ;; A field can be that of a plugin which failed. Then only this agent cannot
  ;; be used.
  (define (checked-agent who name fields)
    (define registry (plugin-registry (here who)))
    (define problem #f)
    (let ([definition
           (checked-fields who name fields
             (lambda (definition)
               (set! problem (agent-problem definition (declared-settings registry)))
               (and (not (some-failed? registry)) problem)))])
      (if problem (object (field "name" name) (field "problem" problem)) definition)))

  ;; FIELDS are as those of an agent's file, its text among them. One that
  ;; cannot be used has a problem, which says why.
  (define (register-agent! name fields)
    (register! 'register-agent! 'agent name (checked-agent 'register-agent! name fields)))
  ;; Whoever defined it, and whether that comes before or after.
  (define (change-agent! name fields)
    (let ([changes (without-fields (checked-agent 'change-agent! name fields) '("name"))])
      (register! 'change-agent! 'agent-change (gensym) (cons* name (of-the-user? (here 'change-agent!)) changes))))
  (define-syntax define-agent
    (syntax-rules () [(_ name [field value] ...) (register-agent! name (list (cons 'field value) ...))]))
  (define-syntax change-agent
    (syntax-rules () [(_ name [field value] ...) (change-agent! name (list (cons 'field value) ...))]))
  ;; What the user sets NAME to, in his init.ss or the nearest project's, or #f.
  (define (set-by-user registry name)
    (exists
      (lambda (layer)
        (let ([own (registry-own layer)]) (and (of-the-user? own) (json-ref (defaults-of own) name))))
      (registry-layers registry)))

  ;; DEFINITION with CHANGES, each (USER? . FIELDS), USER? being whether the user
  ;; wrote them, as BY-USER? is for the definition. What a plugin wrote must not
  ;; loosen the mode that he set, for this agent or for all, by another mode or
  ;; by a rule, as rules that allow come before a mode. Nor may it undo a rule of
  ;; his: the last that matches counts, so his come last.
  (define (settled-definition registry by-user? definition changes)
    (define parts (cons (cons by-user? definition) changes))
    (define (mode-named name) (and name (find-mode registry name)))
    (define for-all-agents (mode-named (set-by-user registry "mode")))
    (define limit
      (fold-left
        (lambda (limit part)
          (if (and (car part) (assoc "mode" (cdr part))) (or (mode-named (json-ref (cdr part) "mode")) for-all-agents) limit))
        for-all-agents parts))
    (define (within-limit? f)
      (or (not limit) (not (string=? (car f) "mode"))
          (let* ([name (json-ref (cdr f))] [mode (if name (mode-named name) for-all-agents)]) (and mode (as-strict? mode limit)))))
    ;; What the last of PARTS that says something of rules has, or #f.
    (define (rules-of parts)
      (fold-left (lambda (found part) (cond [(assoc "rules" (cdr part)) => cdr] [else found])) #f parts))
    (define his (rules-of (filter car parts)))
    (define theirs (rules-of (remp car (if his changes parts))))
    (define rules
      (append (if (and limit (pair? (stopping-rules (json-ref limit "rules")))) (stopping-rules theirs) (items theirs)) (items his)))
    (append
      (remp (lambda (f) (or (memq (cdr f) '(#f null)) (string=? (car f) "rules")))
        (fold-left
          (lambda (agent part) (replace-fields agent (if (car part) (cdr part) (filter within-limit? (cdr part)))))
          '() parts))
      (if (null? rules) '() (field "rules" (list->vector rules)))))
  (define (settled-agent registry entry by-user?)
    (settled-definition registry by-user? (entry-value entry)
      (map cddr (filter (lambda (c) (equal? (cadr c) (entry-name entry))) (registered registry 'agent-change)))))

  ;; As it is for whoever names it. The user who does so takes it with the mode
  ;; and the rules that its author gave it.
  (define (find-agent registry name)
    (let ([entry (find-entry registry 'agent name)]) (and entry (settled-agent registry entry #t))))
  (define (registered-agents registry)
    (map (lambda (a) (find-agent registry (car a))) (registered registry 'agent)))
  ;; As it is for a session that nobody chose an agent for. AGENT is a name, or
  ;; the definition itself. #f when it is not there.
  (define (default-agent registry agent)
    (define chosen (set-by-user registry "agent"))
    (define (chosen? name) (equal? name (if (pair? chosen) (json-ref chosen "name") chosen)))
    (if (string? agent)
        (let ([entry (find-entry registry 'agent agent)])
          (and entry (settled-agent registry entry (or (chosen? agent) (of-the-user? (entry-plugin entry))))))
        (settled-definition registry (chosen? (json-ref agent "name")) agent '())))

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
      (check 'register-rules! "a list of rules" (not (rules-problem (json-ref json "rules"))) rules)
      (register! 'register-rules! 'rules name (json-ref json "rules"))))

  ;; A setting of the plugin's own. OF: which of session, agent and message can
  ;; have it. VALID? gets a value as it is saved, where a list is a vector, and
  ;; says whether it is one of this setting.
  (define (register-setting! given of valid?)
    (define who 'register-setting!)
    (define name (if (symbol? given) (symbol->string given) given))
    (check-name who name)
    (check who (format "a list of some of ~s" declared-scopes)
      (and (list? of) (pair? of) (for-all (lambda (o) (memq o declared-scopes)) of)) of)
    (check-procedure who valid?)
    (when (own-setting? name) (error who (format "~s is a setting of Chai itself" name)))
    (register! who 'setting name (make-declared name of valid?)))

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
    (let* ([maker (here 'registrations)] [new (make-registry from folder '() maker (registry-owner (plugin-registry maker)))])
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

  ;; limit is in milliseconds. home is the plugin that registered it.
  (define-record-type hook (nongenerative) (sealed #t)
    (fields name procedure limit home)
    (protocol
      (lambda (new) (lambda (name procedure limit) (new name procedure limit (here 'make-hook))))))
  ;; Whose it is, or #f when that is the user's own.
  (define (hook-owner hook) (and (not (own? (hook-home hook))) (plugin-name (hook-home hook))))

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
    (when (member name own-methods) (error 'register-method! (format "~s is a method of Chai itself" name)))
    (check-procedure 'register-method! procedure)
    (register! 'register-method! 'method name (make-hook name procedure method-patience)))
  (define method-patience 60000)

  ;; Rules are kept apart: they hold as they are now, also for a session that
  ;; has the other settings since it began, and beside those of others.
  (define (set-default-settings! settings)
    (define who 'set-default-settings!)
    (let* ([json (settings->json settings)] [rules (and json (assoc "rules" json))])
      (check who "a list of settings with their values" json settings)
      (cond [(and rules (rules-problem (cdr rules))) => (lambda (problem) (assertion-violation who problem))])
      (register! who 'defaults (gensym) json)
      (void)))
  (define (defaults-in entries)
    (fold-left (lambda (settings e) (if (eq? (entry-kind e) 'defaults) (replace-fields settings (entry-value e)) settings)) '()
      (reverse entries)))
  ;; In each registry its own come before those of its plugins, whichever line
  ;; is first, or a plugin could undo the mode that the user set.
  (define (default-settings registry)
    (define (defaults-of-layer layer)
      (let-values ([(own others) (partition (lambda (e) (eq? (entry-plugin e) (registry-own layer))) (registry-entries layer))])
        (defaults-in (append own others))))
    (without-fields (fold-right (lambda (layer under) (replace-fields under (defaults-of-layer layer))) '() (registry-layers registry))
      '("rules")))
  ;; The defaults as a session takes them, with the agent whole when it is there.
  (define (configured-settings registry)
    (let* ([settings (default-settings registry)] [named (json-ref settings "agent")] [agent (and named (default-agent registry named))])
      (if agent (replace-fields settings (field "agent" agent)) settings)))

  (define (defaults-of plugin)
    (defaults-in (filter (lambda (e) (eq? (entry-plugin e) plugin)) (registry-entries (plugin-registry plugin)))))
  ;; Those of one registry, a list for each plugin: (WHOSE RULE ...). WHOSE is #f
  ;; for the registry's own.
  (define (default-rules registry)
    (map (lambda (plugin) (cons (and (not (own? plugin)) (described plugin)) (items (json-ref (defaults-of plugin) "rules"))))
         (cons (registry-own registry) (registered-plugins registry))))

  ;; What is wrong with the defaults can be told only once every provider and
  ;; agent is there. A plugin whose own are wrong fails with them. Gives what is
  ;; wrong with the rest, or #f. While a plugin has failed, a setting or a
  ;; provider that is not there can be its, and is missed by those that use it;
  ;; but a mode or an agent can be what was to forbid something.
  (define (check-defaults! registry)
    (define (problem-of settings)
      (define known (known-settings 'session (declared-settings registry)))
      (define failed? (some-failed? registry))
      (settings-problem (if failed? (filter (lambda (s) (assoc (car s) known)) settings) settings) known
        (if failed? values (lambda (name) (find-provider registry name))) (lambda (name) (find-agent registry name))
        (lambda (name) (find-mode registry name))))
    (define (wrong plugin)
      (let ([problem (and (eq? (plugin-state plugin) 'on) (problem-of (defaults-of plugin)))]) (and problem (cons plugin problem))))
    (cond
      [(exists wrong (registered-plugins registry))
       => (lambda (found)
            (take-back! (car found) 'failed (string-append "in its default settings, " (cdr found)))
            (check-defaults! registry))]
      [else (problem-of (default-settings registry))]))

  (define (problem-as scope registry settings)
    (settings-problem settings (known-settings scope (declared-settings registry)) (lambda (name) (find-provider registry name))
      (lambda (name) (find-agent registry name)) (lambda (name) (find-mode registry name))))
  (define (wrong-settings registry settings) (problem-as 'session registry settings))
  ;; Of the turn that a message sent as MODE begins.
  (define (wrong-message-settings registry mode settings)
    (or (message-settings-problem mode settings (declared-settings registry)) (problem-as 'message registry settings)))
  ;; What an agent has is among a session's settings, and not all of it can be
  ;; one of another session.
  (define (session-settings-only registry settings)
    (define known (known-settings 'session (declared-settings registry)))
    (filter (lambda (s) (assoc (car s) known)) settings))

  ;; As they are saved. MODE is that of the message that is to have them.
  (define checked-settings
    (case-lambda
      [(who registry settings) (checked who settings (lambda (json) (wrong-settings registry json)))]
      [(who registry settings mode) (checked who settings (lambda (json) (wrong-message-settings registry mode json)))]))
  (define (checked who settings problem-of)
    (let ([json (settings->json settings)])
      (check who "a list of settings with their values" json settings)
      (let ([problem (problem-of json)])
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

  ;; Runs the file at PATH as part of the plugin that calls this. CHECK gets the
  ;; path and the bytes of this file, and of each that it or a plugin that it
  ;; loads runs or includes, whenever that is, before they are run, and raises
  ;; when they may not be. Each file has definitions of its own, so that two can
  ;; use one name.
  (define load-code
    (case-lambda
      [(path) (load-file 'load-code path (plugin-check (here 'load-code)))]
      [(path check)
       (check-procedure 'load-code check)
       (plugin-check-set! (here 'load-code) check)
       (load-file 'load-code path check)]))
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
