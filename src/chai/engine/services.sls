;;; What a plugin can have done for it outside a call.
(library (chai engine services)
  (export session-setting session-agent session-agents session-mode session-rules session-parent
    session-answers session-status session-records start-session! change-session-settings!
    (rename (send-to-work! message-work!)) ask! answer-to answer-approval!
    save-shared-data! shared-data ask-model show-notice! tell-clients! keep-running!)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine files) (chai engine settings)
    (only (chai engine state) state-setting state-agent state-parent state-allowed state-answers state-folder
      turn-settings state-chosen-setting state-works work-child work-call open-calls call-state-child call-state-id call-asked)
    (chai engine storage)
    (chai engine store) (chai engine registry) (chai engine core) (except (chai engine commands) message-work!)
    (prefix (only (chai engine commands) message-work!) engine:) (only (chai engine sessions) origin-from)
    (prefix (only (chai engine status) session-status) status:))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-session who session) (check who "a session" (session? session) session))
  (define (check-text who value) (check who "a string" (string? value) value))
  (define (state-of-session session) (state-of (session-engine session) (session-id session)))

  ;; As its turn runs, or the next will, whoever chose it; #f when it is not
  ;; set.
  (define (session-setting session name)
    (check-session 'session-setting session)
    (check 'session-setting "a symbol" (symbol? name) name)
    (or (json-ref (session-own session) (symbol->string name))
        (state-setting (configured-state (session-engine session) (state-of-session session)) (symbol->string name))))

  ;; The definition of the agent that it runs with, or ().
  (define (session-agent session)
    (check-session 'session-agent session)
    (or (state-agent (configured-state (session-engine session) (state-of-session session))) '()))
  ;; Of every agent that there is for it.
  (define (session-agents session)
    (check-session 'session-agents session)
    (registered-agents (registry-of-session session)))
  (define (registry-of-session session) (registry-of (session-engine session) (state-of-session session)))

  ;; The definition of its mode, or #f when none is set. One that is no longer
  ;; there has only a name.
  (define (session-mode session)
    (let ([name (session-setting session 'mode)])
      (and name (or (find-mode (registry-of-session session) name) (object (field "name" name))))))

  ;; The session whose call began this one, or #f. It is given as it is for
  ;; this one's work: with the settings of the message for which that is done,
  ;; also once its turn has ended.
  (define (session-parent session)
    (check-session 'session-parent session)
    (let ([parent (state-parent (state-of-session session))] [engine (session-engine session)] [id (session-id session)])
      (and parent (stored-session-exists? (storage (engine-store engine)) (car parent))
           (let* ([s (state-of engine (car parent))] [call (or (call-at-work s id) (cdr parent))]
                  [asked (stored-record (storage (engine-store engine)) (car parent) (or (call-asked call) ""))])
             (make-session engine (car parent) (state-folder s)
               (or (and asked (json-ref (string->json (stored-body asked)) "settings")) '()))))))

  ;; The call that the session CHILD works for now, which is not the one that
  ;; began it when it was asked again; or #f.
  (define (call-at-work s child)
    (or (exists (lambda (w) (and (equal? (work-child w) child) (work-call w))) (state-works s))
        (exists (lambda (c) (and (equal? (call-state-child c) child) (call-state-id c))) (open-calls s))))

  ;; Each source of rules that it has, as (KIND FROM FOLDER RULE ...). KIND is
  ;; default, for those of register-rules!; user; source, for those that a
  ;; source or a plugin's default settings bring; agent, session or message. FROM names it, and relative paths in
  ;; the rules begin at FOLDER.
  (define (session-rules session)
    (check-session 'session-rules session)
    (let* ([state (state-of-session session)] [registry (registry-of-session session)] [agent (session-agent session)])
      (define (source kind from folder rules)
        (if (pair? rules) (list (cons* kind from (or folder (state-folder state)) rules)) '()))
      (append
        (apply append (map (lambda (r) (source 'default (car r) #f (items (cdr r)))) (registered registry 'rules)))
        (apply append
          (map (lambda (layer)
                 (define from (registry-from layer))
                 (apply append
                   (map (lambda (rules)
                          (source (if (or from (car rules)) 'source 'user) (or from (car rules) "your settings") (registry-base layer)
                            (cdr rules)))
                        (default-rules layer))))
               (registry-layers registry)))
        (source 'agent (format "the agent ~a" (json-ref agent "name")) #f (items (json-ref agent "rules")))
        (source 'session "this session" #f (items (state-chosen-setting state "rules")))
        (source 'message "this message" #f (items (json-ref (turn-settings state) "rules")))
        (source 'message "the message that began this" #f (items (json-ref (session-own session) "rules"))))))

  ;; What its user allowed for as long as it lasts: action, resources and
  ;; patterns of each.
  (define (session-answers session)
    (check-session 'session-answers session)
    (state-allowed (state-of-session session)))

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
       (create! engine id folder (checked-settings who (registry-at engine folder) settings) '())
       (view-of engine id (state-of engine id))]))

  (define (change-session-settings! session settings)
    (define who 'change-session-settings!)
    (check-session who session)
    (change! (session-engine session) (session-id session)
      (checked-settings who (registry-of (session-engine session) (state-of-session session)) settings) #f)
    (void))

  ;; As the agent of SESSION, whose work NAME is another session's. It joins
  ;; the turn there, or begins one, and answers a question for this agent. With
  ;; the REQUEST of an earlier message nothing is sent, so a call that is run
  ;; again can send again.
  (define send-to-work!
    (case-lambda
      [(session name text) (send-to-work! session name text #f)]
      [(session name text request)
       (check-session 'message-work! session)
       (check-text 'message-work! name)
       (check-text 'message-work! text)
       (check 'message-work! "a request's id" (or (not request) (string? request)) request)
       (engine:message-work! (session-engine session) (session-id session) name text
         (object (field "kind" "session") (field "name" (session-id session))) request)
       (void)]))

  (define ask-options '(kind holds request))

  ;; Asks the user, outside a call, and gives the question's id without waiting
  ;; for the answer. QUESTION is what ask gives, to allow or to deny, or what
  ;; ask-user! takes. OPTIONS: kind, for clients; holds, whether no model is
  ;; asked before the answer; and request, with which it is asked only once.
  (define ask!
    (case-lambda
      [(session question) (ask! session question '())]
      [(session question options)
       (define who 'ask!)
       (define (option name) (cond [(assq name options) => cdr] [else #f]))
       (check-session who session)
       (check who (format "a list of some of ~s with their values" ask-options)
         (and (list? options) (for-all (lambda (o) (and (pair? o) (memq (car o) ask-options))) options)) options)
       (cdar
         (engine-save! (session-engine session) (session-id session) #f
           (draft "request"
             (object
               (field "kind"
                 (cond [(option 'kind) => symbol->string] [(verdict? question) "approval"] [else "question"]))
               (if (verdict? question)
                   (object (field "text" (verdict-text question)) (verdict-details question))
                   (field "questions" (question-fields who question)))
               (if (option 'holds) (field "holds" #t) '()))
             (option 'request))))]))
  ;; To a question of ask!, as the record has it, or #f.
  (define (answer-to session id)
    (check-session 'answer-to session)
    (cond [(assoc id (state-answers (state-of-session session))) => cdr] [else #f]))

  ;; Answers in the user's place an approval that waits. VALUE is allow or
  ;; deny.
  (define (answer-approval! session id value)
    (check-session 'answer-approval! session)
    (check 'answer-approval! "allow or deny" (memq value '(allow deny)) value)
    (answer-request! (session-engine session) (session-id session) id
      (object (field "value" (symbol->string value)) (field "origin" (origin-from 'answer-approval! #f '()))) #f)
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
       (let* ([engine (session-engine session)] [state (state-of-session session)]
              [registry (registry-of engine state)] [given (checked-settings who registry settings)])
         (define (setting name) (or (json-ref given name) (state-setting state name)))
         (define name (setting "provider"))
         (define provider (and name (find-provider registry name)))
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
         (draft "notice" (object (field "text" text) (field "level" (symbol->string level)) (optional "from" (plugin-name-here)))))
       (void)]))

  ;; An event of the plugin's own, to every client. VALUE is JSON.
  (define (tell-clients! name value)
    (check-text 'tell-clients! name)
    ((engine-tell-clients (engine-here 'tell-clients!)) (object (field "name" name) (field "value" value))))

  ;; Chai ends once it has had no client and nothing to do for a while. It
  ;; stays until the procedure that this gives is called, or the plugin is taken
  ;; back.
  (define (keep-running!)
    (define engine (engine-here 'keep-running!))
    (define held? #t)
    (define withdraw
      (undone-with-plugin! 'keep-running!
        (lambda ()
          (when held?
            (set! held? #f)
            (release! engine)))))
    (hold-open! engine)
    withdraw))
