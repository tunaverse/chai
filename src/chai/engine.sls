(library (chai engine)
  (export
    open-engine close-engine serve-engine! wait-until-idle last-reply

    create-session! delete-session! fork-session! list-sessions
    send! take-back! cancel-turn! continue! answer!
    move! label! session-tree session-history session-state watch-session
    change-settings! compact! reload!

    session-error? session-error-kind

    register-provider! register-tool! register-hook! register-prompt-section!
    set-default-settings! load-plugin)
  (import (chezscheme) (chai engine errors) (chai engine system) (chai engine files) (chai engine settings) (chai engine state)
    (only (chai engine store) with-store wait-store! session-version touch!) (chai engine registry)
    (chai engine core) (chai engine status) (chai engine opening) (chai engine commands) (chai engine server) (only (chai engine sessions) last-words)
    (only (chai engine apart) start-thread))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-engine who engine) (check who "an engine" (engine? engine) engine))
  (define (check-text who value) (check who "a string" (string? value) value))
  (define (check-or-false who what valid? value) (check who what (or (not value) (valid? value)) value))
  (define (check-request who request) (check-or-false who "a request's id" string? request))
  (define (count? n) (and (fixnum? n) (fx>= n 0)))

  (define (check-both who engine session)
    (check-engine who engine)
    (check-text who session))

  (define (checked-settings who engine settings)
    (let ([json (settings->json settings)])
      (check who "a list of settings with their values" json settings)
      (let ([problem
             (settings-problem json (lambda (name) (find-provider (engine-registry engine) name)))])
        (when problem (assertion-violation who problem)))
      json))

  (define (check-session-id who id)
    (check who "an id for a session: letters, digits, dots, - and _" (session-id? id) id))

  ;; ADD-PLUGINS calls register-provider! and its like. When it raises,
  ;; nothing has been opened.
  (define (open-engine folder add-plugins)
    (check 'open-engine "a path" (absolute-path? folder) folder)
    (check 'open-engine "a procedure" (procedure? add-plugins) add-plugins)
    (let ([registry (make-registry)])
      (call-with-registry registry add-plugins)
      (let ([problem (registry-problem registry)])
        (when problem (error 'open-engine (string-append "in the default settings, " problem))))
      (or (start-engine! folder registry (lambda () #f))
          (error 'open-engine "another Chai has this folder open" folder))))

  (define reply-patience 600000)

  ;; PATIENCE is how long, in milliseconds, replies under way may take to
  ;; finish. Turns go on when the folder is opened again.
  (define close-engine
    (case-lambda
      [(engine) (close-engine engine reply-patience)]
      [(engine patience)
       (check-engine 'close-engine engine)
       (check 'close-engine "a number of milliseconds" (count? patience) patience)
       (when (eq? (engine-stage engine) 'running) (stop-engine! engine patience))
       (void)]))

  ;; Answers clients at the Unix socket PATH until one of them asks it to
  ;; stop, and gives stop, or stop-now when replies are not to be waited for;
  ;; or idle once IDLE-LIMIT milliseconds have gone by without a client or
  ;; work, gone when the engine's folder has gone, or closed. The engine stays
  ;; open, and those connected stay so until it is closed.
  (define serve-engine!
    (case-lambda
      [(engine path) (serve-engine! engine path #f)]
      [(engine path idle-limit)
       (check-engine 'serve-engine! engine)
       (check 'serve-engine! "an absolute path" (absolute-path? path) path)
       (check-or-false 'serve-engine! "a number of milliseconds" count? idle-limit)
       (serve engine path idle-limit)]))

  ;; idle, or waiting when only the user can say how it goes on, or working
  ;; when MS milliseconds were not enough.
  (define wait-until-idle
    (case-lambda
      [(engine session) (wait-until-idle engine session #f)]
      [(engine session ms)
       (check-both 'wait-until-idle engine session)
       (check-or-false 'wait-until-idle "a number of milliseconds" count? ms)
       (let ([store (engine-store engine)] [end (and ms (+ (monotonic-milliseconds) ms))])
         (let loop ()
           (let-values ([(version) (version-of engine session)]
                        [(activity why) (activity-of engine session)]
                        [(left) (and end (- end (monotonic-milliseconds)))])
             (cond
               [(string=? activity "waiting") 'waiting]
               [(and (string=? activity "idle") (not (session-busy? engine session))) 'idle]
               [(and left (<= left 0)) 'working]
               [else
                (wait-store! store
                  (lambda () (not (= version (session-version store session)))) left)
                (loop)]))))]))

  (define (last-reply engine session)
    (check-both 'last-reply engine session)
    (last-words (state-of engine session)))

  ;; Gives the session's id. With an ID that there is already, that session
  ;; stays as it is.
  (define create-session!
    (case-lambda
      [(engine folder) (create-session! engine folder '())]
      [(engine folder settings) (create-session! engine folder settings (random-id))]
      [(engine folder settings id)
       (check-engine 'create-session! engine)
       (check 'create-session! "an absolute path" (absolute-path? folder) folder)
       (check-session-id 'create-session! id)
       (let ([settings (checked-settings 'create-session! engine settings)])
         (create! engine id folder settings '())
         id)]))

  (define (delete-session! engine session)
    (check-both 'delete-session! engine session)
    (delete! engine session))

  (define (contents engine messages)
    (map (lambda (message) (parts->content (engine-folder engine) (cdr message))) messages))

  ;; AT is a record of any branch, or #f for the end. Gives the new session's
  ;; id, and what the user is to say again, as move! does.
  (define fork-session!
    (case-lambda
      [(engine session) (fork-session! engine session #f)]
      [(engine session at) (fork-session! engine session at (random-id))]
      [(engine session at id)
       (check-both 'fork-session! engine session)
       (check-or-false 'fork-session! "a record's id" string? at)
       (check-session-id 'fork-session! id)
       (let ([messages (fork! engine session at id)]) (values id (contents engine messages)))]))

  ;; The last active first. BEFORE is the last entry of the page before.
  (define list-sessions
    (case-lambda
      [(engine) (list-sessions engine #f #f)]
      [(engine limit) (list-sessions engine limit #f)]
      [(engine limit before)
       (check-engine 'list-sessions engine)
       (check-or-false 'list-sessions "a number of sessions" count? limit)
       (check-or-false 'list-sessions "an entry of the list" pair? before)
       (if before
           (sessions engine limit (cdr (assoc "active" before)) (cdr (assoc "session" before)))
           (sessions engine limit #f #f))]))

  ;; A REQUEST is an id of the caller's for what it asks. What is asked again
  ;; with the same one is not done twice, and is answered as it was.

  ;; CONTENT is a string, or a list of texts, images and documents. MODE is
  ;; steer, to join the turn that goes on, or follow-up, for one of its own.
  ;; Gives the record's id.
  (define send!
    (case-lambda
      [(engine session content) (send! engine session content 'follow-up)]
      [(engine session content mode) (send! engine session content mode #f)]
      [(engine session content mode request)
       (check-both 'send! engine session)
       (check 'send! "steer or follow-up" (memq mode '(steer follow-up)) mode)
       (check-request 'send! request)
       (cdr (send-message! engine session content (symbol->string mode) "user" request))]))

  (define (message-content engine message)
    (parts->content (engine-folder engine) (cdr (assoc "parts" message))))

  ;; Gives what waited, each as send! takes it.
  (define take-back!
    (case-lambda
      [(engine session) (take-back! engine session #f)]
      [(engine session request)
       (check-both 'take-back! engine session)
       (check-request 'take-back! request)
       (map (lambda (m) (message-content engine m)) (take-back-messages! engine session request))]))

  ;; Ends the turn, or does nothing when it is no longer TURN, and gives what
  ;; waited, as take-back! does.
  (define cancel-turn!
    (case-lambda
      [(engine session) (cancel-turn! engine session #f)]
      [(engine session turn) (cancel-turn! engine session turn #f)]
      [(engine session turn request)
       (check-both 'cancel-turn! engine session)
       (check-or-false 'cancel-turn! "a turn's number" count? turn)
       (check-request 'cancel-turn! request)
       (map (lambda (m) (message-content engine m)) (end-turn! engine session turn request))]))

  (define continue!
    (case-lambda
      [(engine session) (continue! engine session #f)]
      [(engine session turn)
       (check-both 'continue! engine session)
       (check-or-false 'continue! "a turn's number" count? turn)
       (go-on! engine session turn "user" #f)
       (void)]))

  ;; To an approval VALUE is allow or deny, and WORDS are for the model; to a
  ;; question VALUE is a string.
  (define answer!
    (case-lambda
      [(engine session id value) (answer! engine session id value #f)]
      [(engine session id value words)
       (check-both 'answer! engine session)
       (check-text 'answer! id)
       (check 'answer! "allow, deny or a string" (or (string? value) (memq value '(allow deny))) value)
       (check-or-false 'answer! "a string" string? words)
       (answer-request! engine session id (if (symbol? value) (symbol->string value) value) words
         "user" #f)
       (void)]))

  (define (change-settings! engine session settings)
    (check-both 'change-settings! engine session)
    (change! engine session (checked-settings 'change-settings! engine settings) #f)
    (void))

  (define (compact! engine session)
    (check-both 'compact! engine session)
    (ask-for-context! engine session "summary" #f)
    (void))

  (define (reload! engine session)
    (check-both 'reload! engine session)
    (ask-for-context! engine session "reload" #f)
    (void))

  ;; Goes on from the record TO: from just before it when the user said it,
  ;; and from after it otherwise. OPTIONS are from, the end the caller saw;
  ;; summary, #t or what the summary of the branch left is to look for; and
  ;; request, as send! takes it. Gives now, after-summary or nowhere, and what
  ;; the user said there, each as send! takes it.
  (define move!
    (case-lambda
      [(engine session to) (move! engine session to '())]
      [(engine session to options)
       (check-both 'move! engine session)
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
         (let-values ([(moved messages) (move-to! engine session to from summary (option 'request))])
           (values moved (contents engine messages))))]))

  ;; TEXT is #f to take the label away.
  (define (label! engine session id text)
    (check-both 'label! engine session)
    (check-text 'label! id)
    (check-or-false 'label! "a string" string? text)
    (label-record! engine session id text #f)
    (void))

  (define (session-tree engine session)
    (check-both 'session-tree engine session)
    (tree-of engine session))

  ;; The LIMIT last records of the branch that ends at END, or at the end of
  ;; the conversation when it is #f, and the END to ask for those before
  ;; them, or #f.
  (define session-history
    (case-lambda
      [(engine session) (session-history engine session #f)]
      [(engine session end) (session-history engine session end #f)]
      [(engine session end limit)
       (check-both 'session-history engine session)
       (check-or-false 'session-history "a record's id" string? end)
       (check-or-false 'session-history "a number of records" count? limit)
       (history-of engine session end limit)]))

  (define (session-state engine session)
    (check-both 'session-state engine session)
    (session-status engine session))

  (define news-interval 33)

  ;; Calls PROCEDURE on a thread of its own with a kind and a value: record,
  ;; state, live, and deleted at the end. The records are those after number
  ;; N, whose id is ID, or all of them when there is no such record. Gives a
  ;; procedure that ends the watching.
  (define watch-session
    (case-lambda
      [(engine session procedure) (watch-session engine session procedure 0 #f)]
      [(engine session procedure n id)
       (check-both 'watch-session engine session)
       (check 'watch-session "a procedure" (procedure? procedure) procedure)
       (check 'watch-session "a record's number" (count? n) n)
       (check-or-false 'watch-session "a record's id" string? id)
       (let ([watch (watch-from engine session n id)] [store (engine-store engine)] [ended? #f])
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
