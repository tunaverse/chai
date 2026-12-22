;;; What a plugin can have done for it outside a call.
(library (chai engine services)
  (export session-setting session-status session-records start-session! change-session-settings!
    save-shared-data! shared-data ask-model show-notice! tell-clients! keep-running!)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine files) (chai engine settings)
    (prefix (only (chai engine state) session-setting turn-settings) state:) (chai engine storage)
    (chai engine store) (chai engine registry) (chai engine core) (chai engine commands)
    (prefix (only (chai engine status) session-status) status:))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-session who session) (check who "a session" (session? session) session))
  (define (check-text who value) (check who "a string" (string? value) value))
  (define (state-of-session session) (state-of (session-engine session) (session-id session)))

  (define (checked-settings who engine settings)
    (let ([json (settings->json settings)])
      (check who "a list of settings with their values" json settings)
      (let ([problem (wrong-settings (engine-registry engine) json)])
        (when problem (assertion-violation who problem)))
      json))

  ;; As the session runs now, whoever chose it; #f when it is not set.
  (define (session-setting session name)
    (check-session 'session-setting session)
    (check 'session-setting "a symbol" (symbol? name) name)
    (state:session-setting (state-of-session session) (symbol->string name)))

  ;; As clients get it.
  (define (session-status session)
    (check-session 'session-status session)
    (status:session-status (session-engine session) (session-id session)))

  ;; Those of its branch, as clients get them, the LIMIT last.
  (define session-records
    (case-lambda
      [(session) (session-records session #f)]
      [(session limit)
       (check-session 'session-records session)
       (check 'session-records "a number of records" (or (not limit) (and (fixnum? limit) (fx>= limit 0))) limit)
       (let-values ([(records before) (history-of (session-engine session) (session-id session) #f (or limit -1))])
         records)]))

  (define start-session!
    (case-lambda
      [(folder) (start-session! folder '())]
      [(folder settings) (start-session! folder settings (random-id))]
      [(folder settings id)
       (define who 'start-session!)
       (define engine (engine-here who))
       (check who "an absolute path" (absolute-path? folder) folder)
       (check who "an id for a session" (session-id? id) id)
       (create! engine id folder (checked-settings who engine settings) '())
       (view-of engine id (state-of engine id))]))

  (define (change-session-settings! session settings)
    (define who 'change-session-settings!)
    (check-session who session)
    (change! (session-engine session) (session-id session)
      (checked-settings who (session-engine session) settings) #f)
    (void))

  ;; VALUE is JSON.
  (define (save-shared-data! name value)
    (check-text 'save-shared-data! name)
    (set-meta-patiently! (engine-store (engine-here 'save-shared-data!)) (string-append "data " name)
      (json->string value)))
  (define (shared-data name)
    (check-text 'shared-data name)
    (let ([text (stored-meta (storage (engine-store (engine-here 'shared-data))) (string-append "data " name))])
      (and text (string->json text))))

  ;; Asks a model outside the conversation of SESSION, whose spending it adds
  ;; to. PURPOSE says for what, as clients show it. SETTINGS can name another
  ;; provider and model. Gives the reply, whatever became of it.
  (define ask-model
    (case-lambda
      [(session purpose system messages) (ask-model session purpose system messages '())]
      [(session purpose system messages settings)
       (define who 'ask-model)
       (check-session who session)
       (check-text who purpose)
       (check-text who system)
       (let* ([engine (session-engine session)] [given (checked-settings who engine settings)]
              [state (state-of-session session)])
         (define (setting name) (or (json-ref given name) (state:session-setting state name)))
         (define name (setting "provider"))
         (define provider (and name (find-provider (engine-registry engine) name)))
         (unless provider (error who "no provider is set"))
         (unless (setting "model") (error who "no model is set"))
         (let* ([reply
                 (complete provider (setting "model") messages
                   (completion-options [system system] [max-output (setting "max-output")]
                     [effort (let ([effort (setting "effort")]) (and effort (string->symbol effort)))]))]
                [json (message->json reply)])
           (when (json-ref json "usage")
             (engine-save! engine (session-id session) #f
               (draft "usage"
                 (object (field "for" purpose) (field "provider" name) (field "model" (setting "model"))
                   (field "usage" (json-ref json "usage")) (optional "cost" (json-ref json "cost"))))))
           reply))]))

  ;; For the user, and never for the model.
  (define show-notice!
    (case-lambda
      [(session text) (show-notice! session text 'info)]
      [(session text level)
       (check-session 'show-notice! session)
       (check-text 'show-notice! text)
       (check 'show-notice! "info, warning or error" (memq level '(info warning error)) level)
       (engine-save! (session-engine session) (session-id session) #f
         (draft "notice" (object (field "text" text) (field "level" (symbol->string level)))))
       (void)]))

  ;; An event of the plugin's own, to every client. VALUE is JSON.
  (define (tell-clients! name value)
    (check-text 'tell-clients! name)
    ((engine-tell-clients (engine-here 'tell-clients!)) (object (field "name" name) (field "value" value))))

  ;; Chai ends once it has had no client and nothing to do for a while. It
  ;; stays until the procedure that this gives is called.
  (define (keep-running!)
    (define engine (engine-here 'keep-running!))
    (define held? #t)
    (hold-open! engine)
    (lambda ()
      (when held?
        (set! held? #f)
        (release! engine)))))
