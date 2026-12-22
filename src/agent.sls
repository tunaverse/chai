(library (agent)
  (export
    open-agent close-agent serve-agent! wait-until-idle last-reply

    create-session! delete-session! fork-session! list-sessions
    send! take-back! cancel-turn! continue! answer!
    move! label! session-tree session-history session-state watch-session
    change-settings! compact! reload!

    session-error? session-error-kind

    register-provider! register-tool! register-hook! register-prompt-section!
    set-default-settings! load-plugin)
  (import (chezscheme) (agent errors) (agent system) (agent files) (agent settings) (agent state)
    (only (agent store) with-store wait-store! session-version touch!) (agent registry)
    (agent engine) (agent status) (agent opening) (agent commands) (agent server) (only (agent sessions) last-words)
    (only (agent apart) start-thread))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-agent who agent) (check who "an agent" (agent? agent) agent))
  (define (check-text who value) (check who "a string" (string? value) value))
  (define (check-or-false who what valid? value) (check who what (or (not value) (valid? value)) value))
  (define (check-request who request) (check-or-false who "a request's id" string? request))
  (define (count? n) (and (fixnum? n) (fx>= n 0)))

  (define (check-both who agent session)
    (check-agent who agent)
    (check-text who session))

  (define (checked-settings who agent settings)
    (let ([json (settings->json settings)])
      (check who "a list of settings with their values" json settings)
      (let ([problem
             (settings-problem json (lambda (name) (find-provider (agent-registry agent) name)))])
        (when problem (assertion-violation who problem)))
      json))

  (define (check-session-id who id)
    (check who "an id for a session: letters, digits, dots, - and _" (session-id? id) id))

  ;; ADD-PLUGINS calls register-provider! and its like. When it raises,
  ;; nothing has been opened.
  (define (open-agent folder add-plugins)
    (check 'open-agent "a path" (absolute-path? folder) folder)
    (check 'open-agent "a procedure" (procedure? add-plugins) add-plugins)
    (let ([registry (make-registry)])
      (call-with-registry registry add-plugins)
      (let ([problem (registry-problem registry)])
        (when problem (error 'open-agent (string-append "in the default settings, " problem))))
      (or (start-agent! folder registry (lambda () #f))
          (error 'open-agent "another agent has this folder open" folder))))

  (define reply-patience 600000)

  ;; PATIENCE is how long, in milliseconds, replies under way may take to
  ;; finish. Turns go on when the folder is opened again.
  (define close-agent
    (case-lambda
      [(agent) (close-agent agent reply-patience)]
      [(agent patience)
       (check-agent 'close-agent agent)
       (check 'close-agent "a number of milliseconds" (count? patience) patience)
       (when (eq? (agent-stage agent) 'running) (stop-agent! agent patience))
       (void)]))

  ;; Answers clients at the Unix socket PATH until one of them asks it to
  ;; stop, and gives stop, or stop-now when replies are not to be waited for;
  ;; or idle once IDLE-LIMIT milliseconds have gone by without a client or
  ;; work, gone when the agent's folder has gone, or closed. The agent stays
  ;; open, and those connected stay so until it is closed.
  (define serve-agent!
    (case-lambda
      [(agent path) (serve-agent! agent path #f)]
      [(agent path idle-limit)
       (check-agent 'serve-agent! agent)
       (check 'serve-agent! "an absolute path" (absolute-path? path) path)
       (check-or-false 'serve-agent! "a number of milliseconds" count? idle-limit)
       (serve agent path idle-limit)]))

  ;; idle, or waiting when only the user can say how it goes on, or working
  ;; when MS milliseconds were not enough.
  (define wait-until-idle
    (case-lambda
      [(agent session) (wait-until-idle agent session #f)]
      [(agent session ms)
       (check-both 'wait-until-idle agent session)
       (check-or-false 'wait-until-idle "a number of milliseconds" count? ms)
       (let ([store (agent-store agent)] [end (and ms (+ (monotonic-milliseconds) ms))])
         (let loop ()
           (let-values ([(version) (version-of agent session)]
                        [(activity why) (activity-of agent session)]
                        [(left) (and end (- end (monotonic-milliseconds)))])
             (cond
               [(string=? activity "waiting") 'waiting]
               [(and (string=? activity "idle") (not (session-busy? agent session))) 'idle]
               [(and left (<= left 0)) 'working]
               [else
                (wait-store! store
                  (lambda () (not (= version (session-version store session)))) left)
                (loop)]))))]))

  (define (last-reply agent session)
    (check-both 'last-reply agent session)
    (last-words (state-of agent session)))

  ;; Gives the session's id. With an ID that there is already, that session
  ;; stays as it is.
  (define create-session!
    (case-lambda
      [(agent folder) (create-session! agent folder '())]
      [(agent folder settings) (create-session! agent folder settings (random-id))]
      [(agent folder settings id)
       (check-agent 'create-session! agent)
       (check 'create-session! "an absolute path" (absolute-path? folder) folder)
       (check-session-id 'create-session! id)
       (let ([settings (checked-settings 'create-session! agent settings)])
         (create! agent id folder settings '())
         id)]))

  (define (delete-session! agent session)
    (check-both 'delete-session! agent session)
    (delete! agent session))

  (define (contents agent messages)
    (map (lambda (message) (parts->content (agent-folder agent) (cdr message))) messages))

  ;; AT is a record of any branch, or #f for the end. Gives the new session's
  ;; id, and what the user is to say again, as move! does.
  (define fork-session!
    (case-lambda
      [(agent session) (fork-session! agent session #f)]
      [(agent session at) (fork-session! agent session at (random-id))]
      [(agent session at id)
       (check-both 'fork-session! agent session)
       (check-or-false 'fork-session! "a record's id" string? at)
       (check-session-id 'fork-session! id)
       (let ([messages (fork! agent session at id)]) (values id (contents agent messages)))]))

  ;; The last active first. BEFORE is the last entry of the page before.
  (define list-sessions
    (case-lambda
      [(agent) (list-sessions agent #f #f)]
      [(agent limit) (list-sessions agent limit #f)]
      [(agent limit before)
       (check-agent 'list-sessions agent)
       (check-or-false 'list-sessions "a number of sessions" count? limit)
       (check-or-false 'list-sessions "an entry of the list" pair? before)
       (if before
           (sessions agent limit (cdr (assoc "active" before)) (cdr (assoc "session" before)))
           (sessions agent limit #f #f))]))

  ;; A REQUEST is an id of the caller's for what it asks. What is asked again
  ;; with the same one is not done twice, and is answered as it was.

  ;; CONTENT is a string, or a list of texts, images and documents. MODE is
  ;; steer, to join the turn that goes on, or follow-up, for one of its own.
  ;; Gives the record's id.
  (define send!
    (case-lambda
      [(agent session content) (send! agent session content 'follow-up)]
      [(agent session content mode) (send! agent session content mode #f)]
      [(agent session content mode request)
       (check-both 'send! agent session)
       (check 'send! "steer or follow-up" (memq mode '(steer follow-up)) mode)
       (check-request 'send! request)
       (cdr (send-message! agent session content (symbol->string mode) "user" request))]))

  (define (message-content agent message)
    (parts->content (agent-folder agent) (cdr (assoc "parts" message))))

  ;; Gives what waited, each as send! takes it.
  (define take-back!
    (case-lambda
      [(agent session) (take-back! agent session #f)]
      [(agent session request)
       (check-both 'take-back! agent session)
       (check-request 'take-back! request)
       (map (lambda (m) (message-content agent m)) (take-back-messages! agent session request))]))

  ;; Ends the turn, or does nothing when it is no longer TURN, and gives what
  ;; waited, as take-back! does.
  (define cancel-turn!
    (case-lambda
      [(agent session) (cancel-turn! agent session #f)]
      [(agent session turn) (cancel-turn! agent session turn #f)]
      [(agent session turn request)
       (check-both 'cancel-turn! agent session)
       (check-or-false 'cancel-turn! "a turn's number" count? turn)
       (check-request 'cancel-turn! request)
       (map (lambda (m) (message-content agent m)) (end-turn! agent session turn request))]))

  (define continue!
    (case-lambda
      [(agent session) (continue! agent session #f)]
      [(agent session turn)
       (check-both 'continue! agent session)
       (check-or-false 'continue! "a turn's number" count? turn)
       (go-on! agent session turn "user" #f)
       (void)]))

  ;; To an approval VALUE is allow or deny, and WORDS are for the model; to a
  ;; question VALUE is a string.
  (define answer!
    (case-lambda
      [(agent session id value) (answer! agent session id value #f)]
      [(agent session id value words)
       (check-both 'answer! agent session)
       (check-text 'answer! id)
       (check 'answer! "allow, deny or a string" (or (string? value) (memq value '(allow deny))) value)
       (check-or-false 'answer! "a string" string? words)
       (answer-request! agent session id (if (symbol? value) (symbol->string value) value) words
         "user" #f)
       (void)]))

  (define (change-settings! agent session settings)
    (check-both 'change-settings! agent session)
    (change! agent session (checked-settings 'change-settings! agent settings) #f)
    (void))

  (define (compact! agent session)
    (check-both 'compact! agent session)
    (ask-for-context! agent session "summary" #f)
    (void))

  (define (reload! agent session)
    (check-both 'reload! agent session)
    (ask-for-context! agent session "reload" #f)
    (void))

  ;; Goes on from the record TO: from just before it when the user said it,
  ;; and from after it otherwise. OPTIONS are from, the end the caller saw;
  ;; summary, #t or what the summary of the branch left is to look for; and
  ;; request, as send! takes it. Gives now, after-summary or nowhere, and what
  ;; the user said there, each as send! takes it.
  (define move!
    (case-lambda
      [(agent session to) (move! agent session to '())]
      [(agent session to options)
       (check-both 'move! agent session)
       (check-text 'move! to)
       (check 'move! "a list of from, summary and request with their values"
         (and (list? options)
              (for-all (lambda (o) (and (pair? o) (memq (car o) '(from summary request)))) options))
         options)
       (let ([option (lambda (name) (cond [(assq name options) => cdr] [else #f]))])
         (define from (option 'from))
         (define summary (option 'summary))
         (check-or-false 'move! "a record's id" string? from)
         (check 'move! "a boolean or a string" (or (boolean? summary) (string? summary)) summary)
         (check-request 'move! (option 'request))
         (let-values ([(moved messages) (move-to! agent session to from summary (option 'request))])
           (values moved (contents agent messages))))]))

  ;; TEXT is #f to take the label away.
  (define (label! agent session id text)
    (check-both 'label! agent session)
    (check-text 'label! id)
    (check-or-false 'label! "a string" string? text)
    (label-record! agent session id text #f)
    (void))

  (define (session-tree agent session)
    (check-both 'session-tree agent session)
    (tree-of agent session))

  ;; The LIMIT last records of the branch that ends at END, or at the end of
  ;; the conversation when it is #f, and the END to ask for those before
  ;; them, or #f.
  (define session-history
    (case-lambda
      [(agent session) (session-history agent session #f)]
      [(agent session end) (session-history agent session end #f)]
      [(agent session end limit)
       (check-both 'session-history agent session)
       (check-or-false 'session-history "a record's id" string? end)
       (check-or-false 'session-history "a number of records" count? limit)
       (history-of agent session end limit)]))

  (define (session-state agent session)
    (check-both 'session-state agent session)
    (session-status agent session))

  (define news-interval 33)

  ;; Calls PROCEDURE on a thread of its own with a kind and a value: record,
  ;; state, live, and deleted at the end. The records are those after number
  ;; N, whose id is ID, or all of them when there is no such record. Gives a
  ;; procedure that ends the watching.
  (define watch-session
    (case-lambda
      [(agent session procedure) (watch-session agent session procedure 0 #f)]
      [(agent session procedure n id)
       (check-both 'watch-session agent session)
       (check 'watch-session "a procedure" (procedure? procedure) procedure)
       (check 'watch-session "a record's number" (count? n) n)
       (check-or-false 'watch-session "a record's id" string? id)
       (let ([watch (watch-from agent session n id)] [store (agent-store agent)] [ended? #f])
         (define (tell kind value) (unless ended? (procedure kind value)))
         (unless
           (start-thread
             (lambda ()
               (let loop ()
                 (wait-store! store (lambda () (or ended? (watch-due? watch))))
                 (when (and (not ended?) (watch-news! watch tell))
                   (pause! news-interval)
                   (loop))))
             (lambda (c) (when (and c (not (session-gone? c))) (report 'watch-session c))))
           (error 'watch-session "there can be no more threads"))
         (lambda ()
           (with-store store (set! ended? #t))
           (touch! store session)))])))
