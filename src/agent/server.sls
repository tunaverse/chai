(library (agent server)
  (export serve)
  (import (chezscheme) (json) (net) (net unix) (agent json) (agent errors) (agent system)
    (agent apart) (agent rpc) (agent files) (agent settings) (agent presence) (agent state)
    (agent storage) (agent store) (agent registry) (agent engine) (agent client-tools)
    (agent status) (agent commands))

  (define protocol-version 2)

  (define own-pid (foreign-procedure "getpid" () int))
  (define own-user (foreign-procedure "geteuid" () unsigned-32))

  ;; The codes of what is refused, besides JSON-RPC's own.
  (define other-protocol-code 1)
  (define no-hello-code 2)
  (define instance-in-use-code 5)
  (define (session-error-code kind)
    (case kind [(out-of-date) 3] [(unreadable) 4] [(working) 6] [(no-session) 7] [else internal-code]))

  (define-record-type server (nongenerative) (sealed #t)
    (fields agent accepting
            (mutable clients) (mutable used-at)
            (mutable stopping)))   ; #f, stop or stop-now

  ;; The mutable fields are guarded by the store's mutex, so that whatever a
  ;; client is to be sent wakes its sender in one way.
  (define-record-type client (nongenerative) (sealed #t)
    (fields socket
            (mutable outbox) (mutable waiting)   ; lines, latest first, and their number
            (mutable watches)                    ; (session . watch) ...
            (mutable new-watch)                  ; begins once its reply is in the outbox
            (mutable greeted?) (mutable closed?)
            (mutable instance) (mutable notify))
    (protocol (lambda (new) (lambda (socket) (new socket '() 0 '() #f #f #f #f #f)))))

  (define (store-of server) (agent-store (server-agent server)))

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
    (define (something? news?)
      (lambda ()
        (or (client-closed? client) (pair? (client-outbox client)) (and news? (pair? (due))))))
    (let loop ([told-at 0])
      (let ([early (- (+ told-at news-interval) (monotonic-milliseconds))])
        (if (> early 0)
            (wait-store! store (something? #f) early)
            (wait-store! store (something? #t)))
        (unless (client-closed? client)
          (let-values ([(lines entries)
                        (with-store store
                          (let ([lines (reverse (client-outbox client))])
                            (client-outbox-set! client '())
                            (client-waiting-set! client 0)
                            (values lines (if (> early 0) '() (due)))))])
            (for-each send! lines)
            (for-each tell-news! entries)
            (loop (if (null? entries) told-at (monotonic-milliseconds))))))))

  (define (close-client! server client)
    (define store (store-of server))
    (when (client-instance client)
      (disconnect-client! (agent-presence (server-agent server)) (client-instance client) (client-notify client)))
    (let ([first?
           (with-store store
             (let ([first? (not (client-closed? client))])
               (client-closed?-set! client #t)
               (server-clients-set! server (remq client (server-clients server)))
               (server-used-at-set! server (monotonic-milliseconds))
               first?))])
      (wake-waiters! store)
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
    (define agent (server-agent server))
    (define instance (optional-text params "instance"))
    (define about (object (field "protocol" protocol-version) (field "pid" (own-pid))))
    (unless (eqv? (json-ref params "protocol") protocol-version)
      (rpc-refuse other-protocol-code (format "the agent speaks version ~a of the protocol" protocol-version)
        about))
    (when instance
      (let ([notify (lambda (method params) (post! server client (notification-line method params)))])
        (when (client-instance client)
          (disconnect-client! (agent-presence agent) (client-instance client) (client-notify client)))
        (unless (connect-client! (agent-presence agent) instance (text params "run") notify)
          (rpc-refuse instance-in-use-code "another process of this instance is connected"))
        (client-instance-set! client instance)
        (client-notify-set! client notify)
        (wake-waiters! (agent-store agent))))
    (client-greeted?-set! client #t)
    (object about (field "files" (files-folder (agent-folder agent)))
      (optional "problem" (agent-problem agent))))

  (define (place->json saved)
    (if saved (object (field "n" (car saved)) (field "id" (cdr saved))) (object)))

  (define (message->json message)
    (object (field "id" (json-ref message "id")) (field "parts" (json-ref message "parts"))))
  (define (messages->json messages) (list->vector (map message->json messages)))
  (define (places->json messages)
    (list->vector
      (map (lambda (m) (object (field "id" (car m)) (field "parts" (cdr m)))) messages)))

  (define page 200)

  (define (carry-out server client method params)
    (define agent (server-agent server))
    (define store (agent-store agent))
    (define (session)
      (let ([id (text params "session")])
        (unless (stored-session-exists? (storage store) id)
          (refuse 'no-session "there is no such session" id))
        id))
    (define request (optional-text params "request"))
    (define (author) (or (optional-text params "author") "user"))
    (define (new-session name)
      (param params name "an id for a session: letters, digits, dots, - and _" session-id?))
    (define (settings)
      (let* ([given
              (map (lambda (s) (if (eq? (cdr s) 'null) (cons (car s) #f) s))
                   (name-and-values params "settings"))]
             [problem
              (settings-problem given (lambda (name) (find-provider (agent-registry agent) name)))])
        (when problem (wrong-param problem))
        given))
    (define (content)
      (with-param "content"
        (given->content (agent-folder agent) (or (json-ref params "text") (json-ref params "parts")))))
    (define (records->json records before)
      (object (field "records" (list->vector records)) (optional "before" before)))
    (case method
      [("list")
       (let ([before (name-and-values params "before")])
         (object
           (field "sessions"
             (list->vector
               (sessions agent (or (optional-count params "limit") most-sessions) (json-ref before "active")
                 (json-ref before "session"))))))]
      [("create")
       (let ([folder
              (param params "folder" "an absolute path"
                (lambda (f) (and (string? f) (path-absolute? f))))])
         (create! agent (new-session "session") folder (settings) (given-environment params))
         (object))]
      [("delete") (delete! agent (text params "session")) (object)]
      [("state") (session-status agent (session))]
      [("tree") (tree-of agent (session))]
      [("history")
       (call-with-values
         (lambda ()
           (history-of agent (session) (optional-text params "end") (or (optional-count params "limit") page)))
         records->json)]
      [("watch") (watch! agent client (session) params records->json)]
      [("unwatch")
       (let ([id (text params "session")])
         (with-store store
           (client-watches-set! client
             (remp (lambda (entry) (string=? (car entry) id)) (client-watches client))))
         (object))]
      [("send")
       (let ([mode (or (optional-text params "mode") "follow-up")])
         (unless (member mode '("steer" "follow-up")) (wrong-param "mode must be steer or follow-up"))
         (place->json (send-message! agent (session) (content) mode (author) request)))]
      [("take-back")
       (object (field "messages" (messages->json (take-back-messages! agent (session) request))))]
      [("cancel")
       (object
         (field "messages"
           (messages->json (end-turn! agent (session) (turn params) request))))]
      [("continue") (place->json (go-on! agent (session) (turn params) (author) request))]
      [("answer")
       (place->json
         (answer-request! agent (session) (text params "id") (text params "value")
           (optional-text params "words") (author) request))]
      [("settings") (place->json (change! agent (session) (settings) request))]
      [("compact") (place->json (ask-for-context! agent (session) "summary" request))]
      [("reload") (place->json (ask-for-context! agent (session) "reload" request))]
      [("move")
       (let-values ([(moved messages)
                     (move-to! agent (session) (text params "to") (text params "from")
                       (and (json-ref params "summary") (or (optional-text params "instructions") #t)) request)])
         (object (field "moved" (symbol->string moved)) (field "messages" (places->json messages))))]
      [("fork")
       (object
         (field "messages"
           (places->json (fork! agent (session) (optional-text params "at") (new-session "to")))))]
      [("label")
       (place->json
         (label-record! agent (session) (text params "id") (optional-text params "text") request))]
      [("offer-tools") (offer-tools! agent client (session) params)]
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
              [wanted? (return! (agent-presence agent) id (text params "call") outcome)])
         (when wanted? (wake-waiters! store))
         (object (field "wanted" wanted?)))]
      [else (rpc-refuse no-method-code (string-append "there is no method " method))]))

  (define most-sessions 1000000)

  (define (turn params) (param params "turn" "a turn's number" fixnum?))

  (define (given-environment params)
    (let ([given (name-and-values params "environment")])
      (or (and (not (settings-problem (object (field "environment" given)) not)) given)
          (wrong-param "environment must be an object of strings"))))

  (define (watch! agent client session params records->json)
    (define last (optional-count params "last"))
    (define state (state-of agent session))
    (define watch
      (if last
          (make-watch agent session (state-n state))
          (watch-from agent session (or (optional-count params "after") 0) (optional-text params "id"))))
    (define from (field "from" (watch-place watch)))
    (define reply
      (if last
          (call-with-values (lambda () (history-of agent session (state-end state) last))
            (lambda (records before) (object from (records->json records before))))
          from))
    (with-store (agent-store agent) (client-new-watch-set! client (cons session watch)))
    reply)

  (define (offer-tools! agent client session params)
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
          (if (json-ref t "rerunnable") (field "rerunnable" #t) '()))))
    (define tools
      (map offered (vector->list (param params "tools" "a list of tools" vector?))))
    (define names (map (lambda (t) (json-ref t "name")) tools))
    (define (check-names others)
      (let loop ([names names] [taken others])
        (unless (null? names)
          (when (member (car names) taken)
            (wrong-param (format "there is already a tool named ~a" (car names))))
          (loop (cdr names) (cons (car names) taken)))))
    (define own (map agent-tool-name (registered-tools (agent-registry agent))))
    (check-names own)
    (save-when! (agent-store agent) session #f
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
  ;; milliseconds have gone by without a client or work, or the agent is
  ;; closed. Gives stop, stop-now, idle, gone or closed. Clients that are connected
  ;; then stay so until the agent is closed.
  (define (serve agent path idle-limit)
    (define store (agent-store agent))
    (define accepting (make-socket-cancellation))
    (define server (make-server agent accepting '() (monotonic-milliseconds) #f))
    (define (idle?)
      (and idle-limit (null? (server-clients server)) (null? (busy-sessions agent))
           (> (- (monotonic-milliseconds) (server-used-at server)) idle-limit)))
    (define (accept! listener)
      (guard (c [(and (socket-error? c) (memq (socket-error-errno c) '(etimedout ecanceled))) (void)]
                [(socket-error? c) (report 'accept c) (pause! 100)])
        (let ([socket (socket-accept listener look-interval accepting)])
          (if (eqv? (unix-credentials-uid (unix-socket-peer-credentials socket)) (own-user))
              (admit! server socket)
              (socket-close! socket)))))
    (define lock
      (begin
        (ensure-folder! (path-parent path))
        (or (lock-file! (string-append path ".lock"))
            (error 'serve-agent! "another agent answers there" path))))
    (define listener (make-unix-socket 'stream))
    ;; Only who holds the lock may take away a socket that is there.
    (define (remove-socket!) (when (file-exists? path) (delete-file path)))
    (dynamic-wind
      void
      (lambda ()
        (remove-socket!)
        (unix-socket-bind! listener path)
        (chmod path #o600)
        (socket-listen! listener)
        (let loop ()
          (cond
            [(with-store store (server-stopping server)) => values]
            [(not (eq? (agent-stage agent) 'running)) 'closed]
            ;; Nobody could ever read what it would save.
            [(not (file-exists? (path-join (agent-folder agent) "sessions.db"))) 'gone]
            [(idle?) 'idle]
            [else (accept! listener) (loop)])))
      (lambda ()
        (unless (port-closed? lock)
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
