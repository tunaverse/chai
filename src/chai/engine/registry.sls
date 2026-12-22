(library (chai engine registry)
  (export
    make-registry call-with-registry find-tool registered-tools find-provider registered-hooks
    prompt-sections default-settings registry-problem without-keys

    make-agent-tool agent-tool-name agent-tool-description agent-tool-parameters
    agent-tool-start agent-tool-settle agent-tool-cancel
    register-provider! register-tool! register-hook! register-prompt-section!
    set-default-settings! load-plugin

    allow deny ask verdict? verdict-kind verdict-text

    make-outcome outcome? outcome-kind outcome-content outcome-details outcome-text
    done failed not-run unknown

    make-session session? session-engine session-id session-folder

    make-call call-id call-name call-arguments call-argument call-session call-folder
    call-environment call-work-folder make-services
    intend! call-lock! call-progress! ask-user! call-cancelled?)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine settings))

  ;; Filled while the engine opens and only read afterwards, so that no thread
  ;; needs a lock to look something up.
  (define-record-type registry (nongenerative) (sealed #t)
    (fields (mutable tools) (mutable providers) (mutable hooks) (mutable sections)
            (mutable defaults)
            (mutable key-variables))   ; the environment's variables that hold a provider's key
    (protocol (lambda (new) (lambda () (new '() '() '() '() '() '())))))

  (define filling (make-thread-parameter #f))

  (define (call-with-registry registry thunk) (parameterize ([filling registry]) (thunk)))

  (define (open-registry who)
    (or (filling)
        (assertion-violation who
          "nothing can be registered but by the procedure that open-engine is given")))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-name who value)
    (check who "a name" (and (string? value) (not (string=? value ""))) value))
  (define (check-procedure who value) (check who "a procedure" (procedure? value) value))

  (define (replace-named entry entries)
    (cons entry (remp (lambda (e) (string=? (car e) (car entry))) entries)))

  ;; start: the call to an outcome. settle: the call and what it gave intend!
  ;; to an outcome, or not-started; asked after a crash, and after an error
  ;; that came later than intend!. cancel: the same, to ask it to end. Both
  ;; may be #f.
  (define-record-type (agent-tool new-agent-tool agent-tool?) (nongenerative) (sealed #t)
    (fields name description parameters start settle cancel))

  (define make-agent-tool
    (case-lambda
      [(name description parameters start)
       (make-agent-tool name description parameters start #f #f)]
      [(name description parameters start settle)
       (make-agent-tool name description parameters start settle #f)]
      [(name description parameters start settle cancel)
       (check-procedure 'make-agent-tool start)
       (for-each
         (lambda (p) (check 'make-agent-tool "a procedure or #f" (or (not p) (procedure? p)) p))
         (list settle cancel))
       (let ([tool (make-tool name description parameters)])
         (new-agent-tool name description (tool-parameters tool) start settle cancel))]))

  (define (register-tool! tool)
    (let ([registry (open-registry 'register-tool!)])
      (check 'register-tool! "made by make-agent-tool" (agent-tool? tool) tool)
      (registry-tools-set! registry
        (replace-named (cons (agent-tool-name tool) tool) (registry-tools registry)))))

  (define (find-tool registry name)
    (cond [(assoc name (registry-tools registry)) => cdr] [else #f]))
  (define (registered-tools registry) (reverse (map cdr (registry-tools registry))))

  (define (register-provider! name provider)
    (let ([registry (open-registry 'register-provider!)])
      (check-name 'register-provider! name)
      (check 'register-provider! "a provider" (provider? provider) provider)
      ;; Kept when another provider takes this one's place, as the variable
      ;; still holds a key.
      (let ([variable (provider-key-variable provider)])
        (when variable
          (registry-key-variables-set! registry (cons variable (registry-key-variables registry)))))
      (registry-providers-set! registry
        (replace-named (cons name provider) (registry-providers registry)))))
  (define (without-keys registry environment)
    (without-fields environment (registry-key-variables registry)))
  (define (find-provider registry name)
    (cond [(assoc name (registry-providers registry)) => cdr] [else #f]))

  (define hook-points '(before-request before-tool after-tool turn-ended))

  (define (register-hook! point name procedure)
    (let ([registry (open-registry 'register-hook!)])
      (check 'register-hook! (format "one of ~s" hook-points) (memq point hook-points) point)
      (check-name 'register-hook! name)
      (check-procedure 'register-hook! procedure)
      (registry-hooks-set! registry
        (cons (cons* point name procedure) (registry-hooks registry)))))

  (define (registered-hooks registry point)
    (fold-left (lambda (found h) (if (eq? (car h) point) (cons (cdr h) found) found)) '()
      (registry-hooks registry)))

  (define (register-prompt-section! name procedure)
    (let ([registry (open-registry 'register-prompt-section!)])
      (check-name 'register-prompt-section! name)
      (check-procedure 'register-prompt-section! procedure)
      (registry-sections-set! registry (cons (cons name procedure) (registry-sections registry)))))
  (define (prompt-sections registry) (reverse (registry-sections registry)))

  (define (set-default-settings! settings)
    (let ([registry (open-registry 'set-default-settings!)] [settings (settings->json settings)])
      (check 'set-default-settings! "a list of settings with their values" settings settings)
      (registry-defaults-set! registry (replace-fields (registry-defaults registry) settings))))
  (define (default-settings registry) (registry-defaults registry))

  ;; What is wrong with the defaults can be told only once every provider is
  ;; there. #f when nothing is.
  (define (registry-problem registry)
    (settings-problem (registry-defaults registry)
      (lambda (name) (find-provider registry name))))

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
    (fields kind content details))

  (define make-outcome
    (case-lambda
      [(kind content) (make-outcome kind content #f)]
      [(kind content details)
       ;; What cannot be saved must fail here, where the tool can be named.
       (user-message content)
       (check kind "a JSON object" (or (not details) (null? details) (pair? details)) details)
       (when details (json->string details))
       (new-outcome kind content details)]))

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
  (define (ask-user! call question)
    (check 'ask-user! "a string" (string? question) question)
    (service call services-ask question))
  (define (call-cancelled? call) (service call services-cancelled?)))
