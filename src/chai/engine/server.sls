(library (chai engine server)
  (export serve)
  (import (chezscheme) (json) (net) (net unix) (chai engine json) (chai engine errors)
    (chai engine system) (chai engine apart) (chai engine rpc) (chai engine files)
    (chai engine settings) (chai engine presence) (chai engine state) (chai engine storage)
    (chai engine store) (chai engine registry) (chai engine core) (chai engine client-tools)
    (chai engine status) (chai engine commands) (chai engine models) (chai engine sign-ins) (only (chai engine sessions) post-message!)
    (only (chai engine works) read-work end-works! send-call-to-background!))

  (define own-pid (foreign-procedure "getpid" () int))
  (define own-user (foreign-procedure "geteuid" () unsigned-32))

  ;; The codes of what is refused, besides JSON-RPC's own.
  (define other-protocol-code 1)
  (define no-hello-code 2)
  (define instance-in-use-code 5)
  (define (session-error-code kind)
    (case kind
      [(out-of-date) 3] [(unreadable) 4] [(working) 6] [(no-session) 7] [(refused) 8]
      [else internal-code]))

  (define-record-type server (nongenerative) (sealed #t)
    (fields engine accepting
            (mutable clients) (mutable used-at)
            (mutable stopping)))   ; #f, stop or stop-now

  ;; The mutable fields are guarded by the store's mutex, so that whatever a
  ;; client is to be sent wakes its sender in one way.
  (define-record-type client (nongenerative) (sealed #t)
    (fields socket
            (mutable outbox) (mutable waiting)   ; lines, latest first, and their number
            (mutable watches)                    ; (session . watch) ...
            (mutable new-watch)                  ; begins once its reply is in the outbox
            (mutable listed)                     ; session -> (version . entry) as last told to who
                                                 ; watches the list, or #f
            (mutable greeted?) (mutable closed?)
            (mutable instance) (mutable notify)
            (mutable sign-ins))                  ; (id . sign-in) of those that it began and that go on
    (protocol (lambda (new) (lambda (socket) (new socket '() 0 '() #f #f #f #f #f #f '())))))

  (define (store-of server) (engine-store (server-engine server)))

  (define (post! server client line)
    (define store (store-of server))
    (with-store store
      (unless (client-closed? client)
        (client-outbox-set! client (cons line (client-outbox client)))
        (client-waiting-set! client (+ (client-waiting client) 1))
        ;; What a client gets before the reply to watch is of the old watch,
        ;; and what it gets after it of the new one.
        (let ([new (client-new-watch client)])
          (when new
            (client-new-watch-set! client #f)
            (client-watches-set! client
              (cons new
                (remp (lambda (w) (string=? (car w) (car new))) (client-watches client))))))))
    (wake-waiters! store))

  (define news-interval 33)

  ;; The only thread that sends to this client. What a client has not taken
  ;; yet is a place in the records, so a slow one costs nothing.
  (define (send-loop server client)
    (define store (store-of server))
    (define (send! line) (socket-send (client-socket client) line))
    (define (tell-news! entry)
      (define session (car entry))
      (define (tell kind value)
        (send!
          (notification-line (symbol->string kind)
            (object (field "session" session)
              (case kind
                [(deleted) '()]
                [(live) value]
                [else (field (symbol->string kind) value)])))))
      (unless (watch-news! (cdr entry) tell)
        (with-store store (client-watches-set! client (remq entry (client-watches client))))))
    (define (due) (filter (lambda (entry) (watch-due? (cdr entry))) (client-watches client)))
    ;; (session . version) of those that changed since. The store's mutex is
    ;; held.
    (define (changed)
      (define listed (client-listed client))
      (if listed
          (remp
            (lambda (v)
              (let ([told (hashtable-ref listed (car v) #f)]) (and told (= (car told) (cdr v)))))
            (session-versions store))
          '()))
    (define (tell-listed! v)
      (define session (car v))
      (define listed (client-listed client))
      (let ([entry (session-entry (server-engine server) session)]
            [told (hashtable-ref listed session '(#f . untold))])
        (unless (equal? entry (cdr told))
          (send!
            (if entry
                (notification-line "listed" (object (field "session" entry)))
                (notification-line "deleted" (object (field "session" session))))))
        (with-store store (hashtable-set! listed session (cons (cdr v) entry)))))
    (define (something? news?)
      (lambda ()
        (or (client-closed? client) (pair? (client-outbox client))
            (and news? (or (pair? (due)) (pair? (changed)))))))
    (let loop ([told-at 0])
      (let ([early (- (+ told-at news-interval) (monotonic-milliseconds))])
        (if (> early 0)
            (wait-store! store (something? #f) early)
            (wait-store! store (something? #t)))
        (unless (client-closed? client)
          (let-values ([(lines entries sessions)
                        (with-store store
                          (let ([lines (reverse (client-outbox client))])
                            (client-outbox-set! client '())
                            (client-waiting-set! client 0)
                            (if (> early 0) (values lines '() '()) (values lines (due) (changed)))))])
            (for-each send! lines)
            (for-each tell-news! entries)
            (for-each tell-listed! sessions)
            (loop (if (and (null? entries) (null? sessions)) told-at (monotonic-milliseconds))))))))

  (define (close-client! server client)
    (define store (store-of server))
    (when (client-instance client)
      (disconnect-client! (engine-presence (server-engine server)) (client-instance client) (client-notify client)))
    (let ([first?
           (with-store store
             (let ([first? (not (client-closed? client))])
               (client-closed?-set! client #t)
               (server-clients-set! server (remq client (server-clients server)))
               (server-used-at-set! server (monotonic-milliseconds))
               first?))])
      (wake-waiters! store)
      (for-each (lambda (entry) (stop-sign-in! (cdr entry))) (with-store store (client-sign-ins client)))
      (when first?
        (guard (c [(socket-error? c) (void)]) (socket-shutdown! (client-socket client)))
        (socket-close! (client-socket client)))))

  (define longest-line (* 256 1024 1024))
  ;; A client that asks without reading what it is answered waits.
  (define most-waiting 1000)

  (define (read-loop server client)
    (define store (store-of server))
    (unless
      (read-lines! (client-socket client) longest-line
        (lambda (bytes)
          (answer-line! server client bytes)
          (wait-store! store
            (lambda () (or (client-closed? client) (< (client-waiting client) most-waiting))))
          (not (client-closed? client))))
      (socket-send (client-socket client)
        (error-line 'null invalid-request-code "the line is too long" #f) 1)))

  (define (answer-line! server client bytes)
    (let ([message (guard (c [(json-error? c) c]) (bytevector->json bytes))])
      (define (get name) (json-ref message name))
      (define id (and (pair? message) (assoc "id" message)))
      (define (post-error! code text data)
        (post! server client (error-line (if id (cdr id) 'null) code text data)))
      (cond
        [(json-error? message) (post-error! parse-code (condition-text message) #f)]
        [(not (and (pair? message) (string? (get "method")) (params? (get "params"))))
         (post-error! invalid-request-code "not a request" #f)]
        [else
         (let ([line
                (guard (c [(rpc-refusal? c)
                           (error-line (and id (cdr id)) (rpc-refusal-code c) (condition-message c)
                             (rpc-refusal-data c))]
                          [(session-error? c)
                           (error-line (and id (cdr id)) (session-error-code (session-error-kind c))
                             (condition-text c) #f)]
                          [#t
                           (report (get "method") c)
                           (error-line (and id (cdr id)) internal-code (condition-text c) #f)])
                  (result-line (and id (cdr id))
                    (answer server client (get "method") (or (get "params") '()))))])
           (when id (post! server client line)))])))

  (define (params? value) (or (not value) (null? value) (pair? value)))

  (define (answer server client method params)
    ;; hello and stop keep their shape in every version, so that any client
    ;; can tell what is running, and end it.
    (case method
      [("hello") (greet! server client params)]
      [("stop")
       (stop! server (if (json-ref params "now") 'stop-now 'stop))
       (object)]
      [else
       (unless (client-greeted? client) (rpc-refuse no-hello-code "say hello first"))
       (carry-out server client method params)]))

  (define (stop! server how)
    (with-store (store-of server) (server-stopping-set! server how))
    (socket-cancel! (server-accepting server)))

  (define (wrong-param text) (rpc-refuse invalid-params-code text))

  ;; What the libraries say of a value that a client gave is for the client.
  (define-syntax with-param
    (syntax-rules ()
      [(_ name e)
       (guard (c [(assertion-violation? c)
                  (wrong-param (string-append name ": " (condition-text c)))])
         e)]))

  (define (param params name what valid?)
    (let ([value (json-ref params name)])
      (unless (valid? value) (wrong-param (format "~a must be ~a" name what)))
      value))
  (define (text params name) (param params name "a string" string?))
  (define (optional-text params name)
    (param params name "a string" (lambda (value) (or (not value) (string? value)))))
  (define (optional-count params name)
    (param params name "a whole number"
      (lambda (value) (or (not value) (and (fixnum? value) (fx>= value 0))))))
  (define (name-and-values params name)
    (or (param params name "an object" (lambda (value) (or (not value) (null? value) (pair? value)))) '()))

  (define (greet! server client params)
    (define engine (server-engine server))
    (define instance (optional-text params "instance"))
    (define about
      (object (field "protocol" protocol-version) (field "version" program-version) (field "pid" (own-pid))))
    (unless (eqv? (json-ref params "protocol") protocol-version)
      (rpc-refuse other-protocol-code (format "Chai speaks version ~a of the protocol" protocol-version)
        about))
    (when instance
      (let ([notify (lambda (method params) (post! server client (notification-line method params)))])
        (when (client-instance client)
          (disconnect-client! (engine-presence engine) (client-instance client) (client-notify client)))
        (unless (connect-client! (engine-presence engine) instance (text params "run") notify)
          (rpc-refuse instance-in-use-code "another process of this instance is connected"))
        (client-instance-set! client instance)
        (client-notify-set! client notify)
        (wake-waiters! (engine-store engine))))
    (client-greeted?-set! client #t)
    (object about (field "files" (files-folder (engine-folder engine)))
      (optional "problem" (engine-problem engine)) (failed-plugins-field engine)))

  (define (place->json saved)
    (if saved (object (field "n" (car saved)) (field "id" (cdr saved))) (object)))

  ;; What a client needs to have a message said again.
  (define (words-of body)
    (filter (lambda (f) (member (car f) '("parts" "typed" "label" "origin" "settings"))) body))
  (define (message->json message)
    (object (field "id" (json-ref message "id")) (words-of message)))
  (define (messages->json messages) (list->vector (map message->json messages)))
  (define (places->json messages)
    (list->vector
      (map (lambda (m) (object (field "id" (car m)) (words-of (cdr m)))) messages)))

  (define (carry-out server client method params)
    (define engine (server-engine server))
    (define store (engine-store engine))
    (define (session)
      (let ([id (text params "session")])
        (unless (stored-session-exists? (storage store) id)
          (refuse 'no-session "there is no such session" id))
        id))
    (define request (optional-text params "request"))
    (define (origin)
      (let ([label (optional-text params "client")])
        (append user-origin (optional "client" label))))
    (define (new-session name)
      (param params name "an id for a session: letters, digits, dots, - and _" session-id?))
    (define (registry-here) (registry-of engine (state-of engine (session))))
    ;; Of a session, or of a folder where one is to be made, or for all.
    (define (registry-asked)
      (cond
        [(optional-text params "session") (registry-here)]
        [(param params "folder" "an absolute path" (lambda (v) (or (not v) (absolute-path? v))))
         => (lambda (folder) (registry-at engine folder))]
        [else (engine-registry engine)]))
    (define (described names definitions)
      (list->vector
        (map (lambda (d) (filter (lambda (f) (member (car f) names)) d)) definitions)))
    (define (settings registry)
      (let* ([given (name-and-values params "settings")] [problem (wrong-settings registry given)])
        (when problem (wrong-param problem))
        given))
    (define (message-settings registry mode)
      (let ([given (name-and-values params "settings")])
        (cond
          [(wrong-message-settings registry mode given) => wrong-param]
          [(null? given) '()]
          [else (field "settings" given)])))
    (define (plugin->json p)
      (object (field "name" (plugin-name p)) (optional "from" (plugin-from p)) (field "state" (symbol->string (plugin-state p)))
        (optional "problem" (plugin-problem p))))
    (define (summary)
      (let ([given (assoc "summary" params)])
        (cond
          [(not given) 'as-set]
          [(json-ref (cdr given)) (or (optional-text params "instructions") #t)]
          [else #f])))
    (define (content)
      (with-param "content"
        (given->content (engine-folder engine) (or (json-ref params "text") (json-ref params "parts")))))
    (define (records->json records before)
      (object (field "records" (list->vector records)) (optional "before" before)))
    (case method
      [("list")
       (let ([before (name-and-values params "before")])
         (object
           (field "sessions"
             (list->vector
               (sessions engine (optional-count params "limit") (json-ref before "active")
                 (json-ref before "session") (optional-text params "search"))))))]
      [("create")
       (let ([folder (param params "folder" "an absolute path" absolute-path?)])
         (create! engine (new-session "session") folder (settings (registry-at engine folder)) (given-environment params))
         (object))]
      [("defaults")
       ;; What counts for / counts in every folder.
       (let ([folder (or (param params "folder" "an absolute path" (lambda (v) (or (not v) (absolute-path? v)))) "/")])
         (object (field "settings" (new-session-settings engine folder (settings (registry-at engine folder))))))]
      [("delete") (delete! engine (text params "session")) (object)]
      [("state") (session-status engine (session))]
      [("tree") (tree-of engine (session) (json-ref params "all"))]
      [("watch-list")
       (with-store store
         (let ([listed (make-hashtable string-hash string=?)])
           (for-each (lambda (v) (hashtable-set! listed (car v) (cons (cdr v) 'untold))) (session-versions store))
           (client-listed-set! client listed)))
       (object)]
      [("unwatch-list") (with-store store (client-listed-set! client #f)) (object)]
      [("agents")
       (object
         (field "agents"
           (described '("name" "description" "model" "effort" "mode" "hidden" "problem")
             (registered-agents (registry-asked)))))]
      [("modes")
       (object (field "modes" (described '("name" "description") (registered-modes (registry-asked)))))]
      [("plugins")
       (object
         (field "plugins"
           (list->vector (map plugin->json (apply append (map registered-plugins (registry-layers (registry-asked))))))))]
      [("models") (object (field "models" (list->vector (known-models (registry-asked)))))]
      [("history")
       (call-with-values
         (lambda ()
           (history-of engine (session) (optional-text params "end") (optional-count params "limit")))
         records->json)]
      [("watch") (watch! engine client (session) params records->json)]
      [("unwatch")
       (let ([id (text params "session")])
         (with-store store
           (client-watches-set! client
             (remp (lambda (entry) (string=? (car entry) id)) (client-watches client))))
         (object))]
      [("send")
       (let ([mode (or (optional-text params "mode") "follow-up")])
         (unless (member mode '("steer" "follow-up")) (wrong-param "mode must be steer or follow-up"))
         (place->json
           (post-message! save! engine (session) (content) (origin)
             (object (field "mode" mode) (optional "typed" (optional-text params "typed"))
               (optional "label" (optional-text params "label"))
               (optional "replaces" (optional-text params "replaces"))
               (message-settings (registry-here) mode))
             request)))]
      [("take-back")
       (object
         (field "messages"
           (messages->json (take-back-messages! engine (session) (optional-text params "id") request))))]
      [("cancel")
       (object
         (field "messages"
           (messages->json (end-turn! engine (session) (turn params) request))))]
      [("continue") (place->json (go-on! engine (session) (turn params) (origin) request))]
      [("answer")
       (place->json
         (answer-request! engine (session) (text params "id")
           (object (optional "value" (optional-text params "value"))
             (optional "scope" (optional-text params "scope"))
             (optional "words" (optional-text params "words"))
             (let ([answers (name-and-values params "answers")])
               (if (null? answers) '() (field "answers" answers)))
             (field "origin" (origin)))
           request))]
      [("settings") (place->json (change! engine (session) (settings (registry-here)) request))]
      [("compact") (place->json (ask-for-context! engine (session) "summary" (optional-text params "instructions") request))]
      [("reload") (place->json (ask-for-context! engine (session) "reload" #f request))]
      [("move")
       (let-values ([(moved messages)
                     (move-to! engine (session) (text params "to") (text params "from")
                       (summary) request)])
         (object (field "moved" (symbol->string moved)) (field "messages" (places->json messages))))]
      [("read-work")
       (let-values ([(text at running?)
                     (read-work engine (session) (text params "work") (or (optional-count params "from") 0))])
         (object (field "text" text) (field "at" at) (field "running" running?)))]
      [("message-work")
       (place->json (message-work! engine (session) (text params "work") (text params "text") (origin) request))]
      [("stop-work") (end-works! engine (session) (optional-text params "work")) (object)]
      [("send-to-background")
       (object (field "work" (send-call-to-background! engine (session) (text params "call"))))]
      [("import")
       (import! engine (new-session "session") (vector->list (param params "records" "a list of records" vector?)))
       (object)]
      [("hide")
       (place->json
         (hide! engine (session)
           (vector->list
             (param params "records" "a list of records' ids"
               (lambda (v) (and (vector? v) (> (vector-length v) 0) (for-all string? (vector->list v))))))
           request))]
      [("fork")
       (object
         (field "messages"
           (places->json (fork! engine (session) (optional-text params "at") (new-session "to")))))]
      [("label")
       (place->json
         (label-record! engine (session) (text params "id") (optional-text params "text") request))]
      [("offer-tools") (offer-tools! engine client (session) params)]
      [("tool-result")
       (let* ([kind (or (optional-text params "outcome") "done")]
              [outcome
               (begin
                 (unless (member kind '("done" "failed" "not-run"))
                   (wrong-param "outcome must be done, failed or not-run"))
                 (with-param "outcome"
                   (make-outcome (string->symbol kind) (content)
                     (json-ref params "details"))))]
              [id (text params "session")]
              [wanted? (return! (engine-presence engine) id (text params "call") outcome)])
         (when wanted? (wake-waiters! store))
         (object (field "wanted" wanted?)))]
      [("accounts") (object (field "accounts" (list->vector (accounts-status engine (registry-asked)))))]
      [("sign-in") (sign-in! server client (registry-asked) (text params "id") (text params "name") (optional-text params "account")) (object)]
      [("answer-sign-in")
       (cond [(give-to-sign-in! (sign-in-under-way server client params) (text params "text")) => wrong-param] [else (object)])]
      [("stop-sign-in") (stop-sign-in! (sign-in-under-way server client params)) (object)]
      [("sign-out")
       (object (field "account" (sign-out! engine (registry-asked) (text params "name") (optional-text params "account"))))]
      [else (plugin-method engine method params)]))

  ;; It is this client's alone, and ends with it: whoever is shown the address
  ;; is also who gives back what it leads to.
  (define (sign-in! server client registry id name account)
    (define store (store-of server))
    (define engine (server-engine server))
    (define registered (find-account registry name))
    (define (forget!)
      (with-store store
        (client-sign-ins-set! client (remp (lambda (entry) (string=? (car entry) id)) (client-sign-ins client)))))
    (define (tell kind fields)
      (when (eq? kind 'ended) (forget!))
      (post! server client
        (notification-line (if (eq? kind 'ended) "signed-in" "sign-in-shown") (object (field "id" id) fields))))
    (when (with-store store (assoc id (client-sign-ins client))) (wrong-param "there is already a sign-in with this id"))
    (unless registered (wrong-param (format "nothing named ~a can be signed in to" name)))
    (let ([s (make-sign-in account tell)])
      ;; A client can have left meanwhile, and what it began was then stopped.
      (if (with-store store
            (client-sign-ins-set! client (cons (cons id s) (client-sign-ins client)))
            (client-closed? client))
          (forget!)
          (run-sign-in! engine registered s))))

  (define (sign-in-under-way server client params)
    (define id (text params "id"))
    (cond
      [(with-store (store-of server) (assoc id (client-sign-ins client))) => cdr]
      [else (wrong-param "there is no such sign-in")]))

  (define (plugin-method engine method params)
    (define procedure (find-registered (engine-registry engine) 'method method))
    (unless procedure (rpc-refuse no-method-code (string-append "there is no method " method)))
    (let ([result (run-hook engine procedure (lambda () #f) params)])
      (case (ending-how result)
        [(returned) (ending-value result)]
        [(raised) (rpc-refuse internal-code (condition-text (ending-value result)))]
        [else (rpc-refuse internal-code "it took too long")])))

  (define (turn params) (param params "turn" "a turn's number" fixnum?))

  (define (given-environment params)
    (let ([given (name-and-values params "environment")])
      (or (and (not (settings-problem (object (field "environment" given)) (known-settings 'session '()) not not not)) given)
          (wrong-param "environment must be an object of strings"))))

  (define (watch! engine client session params records->json)
    (define last (optional-count params "last"))
    (define state (state-of engine session))
    (define watch
      (if last
          (make-watch engine session (state-n state))
          (watch-from engine session (or (optional-count params "after") 0) (optional-text params "id"))))
    (define from (field "from" (watch-place watch)))
    (define reply
      (if last
          (call-with-values (lambda () (history-of engine session (state-end state) last))
            (lambda (records before) (object from (records->json records before))))
          from))
    (unless (with-store (engine-store engine) (assoc session (client-watches client)))
      (announce! engine 'session-opened (view-of engine session state) '()))
    (with-store (engine-store engine) (client-new-watch-set! client (cons session watch)))
    reply)

  (define (offer-tools! engine client session params)
    (define instance
      (or (client-instance client)
          (rpc-refuse no-hello-code "say hello with an instance and a run first")))
    (define (offered t)
      (let ([tool
             (with-param "tools"
               (make-agent-tool (json-ref t "name") (or (json-ref t "description") "")
                 (or (json-ref t "parameters") '()) void))])
        (object (field "name" (agent-tool-name tool))
          (field "description" (agent-tool-description tool))
          (field "parameters" (agent-tool-parameters tool)) (field "client" instance)
          (apply object
            (map (lambda (trait) (if (eq? (json-ref t trait) #t) (field trait #t) '()))
                 '("rerunnable" "reads-only" "alone" "needs-user")))
          (let ([touches (json-ref t "touches")])
            (cond
              [(not touches) '()]
              [(touches-problem touches) => wrong-param]
              [else (field "touches" touches)])))))
    (define tools
      (map offered (vector->list (param params "tools" "a list of tools" vector?))))
    (define names (map (lambda (t) (json-ref t "name")) tools))
    (define (check-names others)
      (let loop ([names names] [taken others])
        (unless (null? names)
          (when (member (car names) taken)
            (wrong-param (format "there is already a tool named ~a" (car names))))
          (loop (cdr names) (cons (car names) taken)))))
    (define own (map agent-tool-name (registered-tools (registry-of engine (state-of engine session)))))
    (check-names own)
    (save-when! (engine-store engine) session
      (lambda (s)
        (let ([now (assoc instance (state-offered s))]
              [others (remp (lambda (o) (equal? (car o) instance)) (state-offered s))])
          (check-names
            (map (lambda (t) (json-ref t "name")) (apply append (map cdr others))))
          (and (not (equal? tools (if now (cdr now) '())))
               (list
                 (draft "tools-offered"
                   (object (field "client" instance) (field "tools" (list->vector tools)))))))))
    (object))

  (define look-interval 1)

  ;; Answers clients at the socket PATH until one asks it to stop, IDLE-LIMIT
  ;; milliseconds have gone by without a client or work, or the engine is
  ;; closed. Gives stop, stop-now, idle, gone or closed. Clients that are connected
  ;; then stay so until the engine is closed.
  (define (serve engine path idle-limit)
    (define store (engine-store engine))
    (define accepting (make-socket-cancellation))
    (define server (make-server engine accepting '() (monotonic-milliseconds) #f))
    (define (idle?)
      (and idle-limit (null? (server-clients server)) (null? (busy-sessions engine)) (not (calls-at-work? engine))
           (not (held-open? engine)) (not (events-left? engine))
           (> (- (monotonic-milliseconds) (server-used-at server)) idle-limit)))
    (define (accept! listener)
      (guard (c [(and (socket-error? c) (memq (socket-error-errno c) '(etimedout ecanceled))) (void)]
                [(socket-error? c) (report 'accept c) (pause! 100)])
        (let* ([socket (socket-accept listener look-interval accepting)]
               [user
                (guard (c [#t
                           (socket-close! socket)
                           ;; macOS does not tell who a client was that has left.
                           (unless (and (socket-error? c) (eq? (socket-error-errno c) 'enotconn)) (raise c))
                           #f])
                  (unix-credentials-uid (unix-socket-peer-credentials socket)))])
          (cond
            [(not user) (void)]
            [(eqv? user (own-user)) (admit! server socket)]
            [else (socket-close! socket)]))))
    (define lock
      (begin
        (ensure-folder! (path-parent path))
        (or (lock-file! (string-append path ".lock"))
            (error 'serve-engine! "another Chai answers there" path))))
    (define (tell-clients event)
      (for-each
        (lambda (client)
          (when (client-greeted? client) (post! server client (notification-line "event" event))))
        (with-store store (server-clients server))))
    (define listener (make-unix-socket 'stream))
    ;; Only who holds the lock may take away a socket that is there.
    (define (remove-socket!) (when (file-exists? path) (delete-file path)))
    (dynamic-wind
      void
      (lambda ()
        (remove-socket!)
        (engine-tell-clients-set! engine tell-clients)
        (unix-socket-bind! listener path)
        (chmod path #o600)
        (socket-listen! listener)
        (let loop ()
          (cond
            [(with-store store (server-stopping server)) => values]
            [(not (eq? (engine-stage engine) 'running)) 'closed]
            ;; Nobody could ever read what it would save.
            [(not (file-exists? (path-join (engine-folder engine) "sessions.db"))) 'gone]
            [(idle?) 'idle]
            [else (accept! listener) (loop)])))
      (lambda ()
        (unless (port-closed? lock)
          (engine-tell-clients-set! engine void)
          (socket-close! listener)
          (remove-socket!)
          (close-port lock)))))

  (define (admit! server socket)
    (define client (make-client socket))
    (define (ended c)
      (when (and c (not (socket-error? c)) (not (session-gone? c))) (report 'client c))
      (close-client! server client))
    (with-store (store-of server)
      (server-clients-set! server (cons client (server-clients server))))
    (start-thread (lambda () (send-loop server client)) ended)
    (start-thread (lambda () (read-loop server client)) ended)))
