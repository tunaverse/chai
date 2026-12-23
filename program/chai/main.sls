(library (chai main)
  (export main)
  (import (chezscheme) (json) (ai) (chai engine) (chai plugin) (chai engine json)
    (chai engine apart)
    (only (chai engine system) path-join ensure-folder! pause! monotonic-milliseconds lock-file! random-id)
    (only (chai engine fetched) update-plugins!) (only (chai engine rpc) program-version)
    (only (chai engine registry) make-registry call-with-registry run-plugin! check-defaults! failed-plugins plugin-name plugin-problem)
    (only (chai engine opening) start-engine!)
    (only (chai engine store) open-store close-store! storage)
    (only (chai engine storage) storage-trouble? stored-session-exists? stored-session-list stored-records)
    (only (chai engine tree) record->json) (chai places) (chai tools bash) (chai tools files) (chai tools search)
    (chai tools conversing) (chai tools work) (chai rules) (chai agents) (chai projects) (chai instructions) (chai compaction) (chai launch) (prefix (chai client) engine:))

  (define usage
    "usage: chai start          connect to Chai, or start it, and print its socket
       chai stop [--now]    let replies finish, or cut them, and stop; commands go on
       chai restart [--now]
       chai list            the sessions, the last active first
       chai export SESSION  a session's records, one JSON object on a line
       chai import FILE     makes a session of what export wrote, and prints its id
       chai update          fetches what is new of the plugins that init.ss uses
       chai version
")

  (define (say text)
    (display text (console-error-port))
    (newline (console-error-port)))

  ;; Those of the prompt come in the order in which the model is told their
  ;; sections. Without rules, or the question whether a project is trusted, what
  ;; the user has forbidden could run.
  (define (add-own!)
    (define trusted-projects (lambda (folder) '()))
    (define-syntax plugin
      (syntax-rules (required)
        [(_ name [required] body ...) (run-plugin! name #f #t (lambda () body ...))]
        [(_ name body ...) (run-plugin! name #f #f (lambda () body ...))]))
    (plugin "keys"
      (register-provider! "anthropic" (anthropic (key-from-variable "ANTHROPIC_API_KEY")))
      (register-provider! "openai" (openai (key-from-variable "OPENAI_API_KEY")))
      (register-hook! 'request "provider" no-model-chosen))
    (plugin "bash" (add-bash!))
    (plugin "files" (for-each register-tool! (list read-tool edit-tool write-tool)))
    (plugin "search" (for-each register-tool! (list grep-tool find-tool ls-tool)))
    (plugin "ask" (register-tool! ask-tool))
    (plugin "subagents" (for-each register-tool! (list subagent-tool work-tool)))
    (plugin "rules" [required] (add-rules! (path-join (settings-folder) "allowed.rules") (home)))
    (plugin "prompt"
      (register-prompt-section! "identity" identity)
      (register-prompt-section! "environment" surroundings))
    (plugin "context-files" (add-context-files! (settings-folder)))
    (plugin "agents" (add-agents! (path-join (settings-folder) "agents")))
    (plugin "projects" [required] (set! trusted-projects (add-projects! (home))))
    (plugin "skills" (add-skills! (skills-folders) trusted-projects))
    (plugin "compaction" (add-compaction!)))

  (define (no-model-chosen session)
    (and (not (and (session-setting session 'provider) (session-setting session 'model)))
         (deny
           (format "No ~a is chosen. Choose one in ~a, such as with (set-default-settings! '((provider . \"anthropic\") (model . \"claude-opus-5-6\"))), and then chai restart."
             (if (session-setting session 'provider) "model" "provider") (path-join (settings-folder) "init.ss")))))

  ;; The engine's own come first, so that init.ss can turn one off. Whatever it
  ;; does, clients must be able to see what is wrong with it.
  (define (load-plugins! registry)
    (define init (path-join (settings-folder) "init.ss"))
    (define result
      (run-apart #f (lambda () #f)
        (lambda ()
          (call-with-registry registry
            (lambda ()
              (add-own!)
              (when (file-exists? init)
                (parameterize ([source-directories (list (settings-folder))]) (load-code init))))))))
    (cond
      [(eq? (ending-how result) 'raised)
       (string-append "init.ss did not load: " (condition-text (ending-value result)))]
      [(check-defaults! registry)
       => (lambda (problem) (string-append "in the settings of init.ss, " problem))]
      [else #f]))
  (define (say-failed! failed)
    (for-each (lambda (p) (say (format "the plugin ~a did not load, and is left out: ~a" (car p) (cdr p)))) failed))

  (define idle-limit 600000)

  ;; 0 when it was stopped, and 3 when another runs already.
  (define (serve)
    (define folder (data-folder))
    (define (answered?)
      (let ([connection (engine:connect (socket-path))])
        (and connection (begin (engine:hang-up! connection) #t))))
    (define (open)
      (let ([registry (make-registry)])
        (cond
          [(start-engine! folder registry
             (lambda ()
               (let ([problem (load-plugins! registry)])
                 (when problem (say problem))
                 (say-failed! (map (lambda (p) (cons (plugin-name p) (plugin-problem p))) (failed-plugins registry)))
                 problem)))]
          [(answered?) #f]
          ;; Another one ends, or reads the sessions for its user.
          [else (pause! 100) (open)])))
    ;; #f stands for trouble, as what open gives can be #f too.
    (define (opened told?)
      (let ([result
             (guard (c [(storage-trouble? c)
                        (unless told?
                          (say (string-append "Waiting, as nothing can be saved: " (condition-text c))))
                        #f])
               (list (open)))])
        (cond [result (car result)] [else (pause! 1000) (opened #t)])))
    (let ([engine (opened #f)])
      (cond
        [(not engine) 3]
        [else
         (let ([why (serve-engine! engine (socket-path) idle-limit)])
           (if (eq? why 'stop) (close-engine engine) (close-engine engine 0))
           0)])))

  ;; #f also for one that is about to end.
  (define (connected)
    (let ([connection (engine:connect (socket-path))])
      (and connection
           (guard (c [(engine:other-protocol? c)
                      (error 'chai
                        (string-append (engine:refused-message c)
                          ", which this program does not. chai restart puts this one in its place"))]
                     [(engine:ended? c) (engine:hang-up! connection) #f])
             (engine:hello connection)
             connection))))

  (define (start program)
    (or (connected)
        (let ([launched? (begin (ensure-folder! (data-folder)) (launch program))]
              [began (monotonic-milliseconds)])
          (let loop ([told? #f])
            (cond
              [(connected) => values]
              [(not (launched?))
               ;; Another one may have come before it.
               (or (connected)
                   (error 'chai (string-append "Chai did not start. Its log is " (log-path))))]
              [(and (not told?) (> (- (monotonic-milliseconds) began) 5000))
               (say (string-append "Waiting for Chai. Its log is " (log-path)))
               (loop #t)]
              [else (pause! 20) (loop told?)])))))

  (define (start-and-tell program)
    (let ([connection (start program)])
      (when (engine:engine-problem connection) (say (engine:engine-problem connection)))
      (say-failed! (engine:failed-plugins connection))
      (engine:hang-up! connection)
      (printf "~a\n" (socket-path))))

  (define (folder-free?)
    (let ([lock (lock-file! (path-join (data-folder) "lock"))])
      (and lock (begin (close-port lock) #t))))

  ;; False when there was none.
  (define (stop now?)
    (let ([connection (engine:connect (socket-path))])
      (and connection
           (begin
             (guard (c [(engine:ended? c) (void)])
               (engine:call connection "stop" (if now? (object (field "now" #t)) (object))))
             (engine:hang-up! connection)
             (let loop () (unless (folder-free?) (pause! 20) (loop)))
             #t))))

  ;; ASK gets a connection to the engine. When none runs, READ gets what it
  ;; saved, as starting one would have its unfinished turns go on.
  (define (ask-or-read ask read)
    (define folder (data-folder))
    (let loop ()
      (cond
        [(connected) => (lambda (connection) (ask connection) (engine:hang-up! connection))]
        [(not (file-exists? (path-join folder "sessions.db"))) (read #f)]
        [(open-store folder)
         => (lambda (store)
              (dynamic-wind void (lambda () (read (storage store))) (lambda () (close-store! store))))]
        [else (pause! 50) (loop)])))

  (define (first-line text)
    (let* ([line (call-with-port (open-input-string text) get-line)] [line (if (eof-object? line) "" line)])
      (if (> (string-length line) 60) (string-append (substring line 0 60) "...") line)))

  (define (when-active seconds)
    (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
      (format "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d" (date-year d) (date-month d) (date-day d)
        (date-hour d) (date-minute d))))

  (define (padded text) (format "~10a" text))
  (define (show-session s)
    (printf "~a  ~a  ~a  ~a  ~a\n" (json-ref s "session") (when-active (json-ref s "active"))
      (padded (or (json-ref s "activity") "")) (or (json-ref s "folder") "")
      (first-line (or (json-ref s "name") (json-ref s "first") ""))))

  (define all 1000000000)

  (define (show-sessions)
    (ask-or-read
      (lambda (connection)
        (vector-for-each show-session (json-ref (engine:call connection "list" (object)) "sessions")))
      (lambda (storage)
        (when storage
          (for-each show-session
            (map (lambda (row)
                   (append (list (cons "session" (vector-ref row 0)) (cons "active" (vector-ref row 2)))
                     (string->json (vector-ref row 4))))
                 (stored-session-list storage all #f #f #f)))))))

  (define (show-record record) (printf "~a\n" (json->string record)))

  (define (export-session id)
    (ask-or-read
      (lambda (connection)
        (engine:call connection "watch" (object (field "session" id)))
        ;; The first state comes once every record it follows from has.
        (let loop ()
          (let ([news (engine:next-news connection)])
            (case (json-ref news "method")
              [("record") (show-record (json-ref news "params" "record")) (loop)]
              [("state") (void)]
              [else (loop)]))))
      (lambda (storage)
        (unless (and storage (stored-session-exists? storage id))
          (error 'chai "there is no such session" id))
        (for-each (lambda (row) (show-record (record->json row))) (stored-records storage id 0 all)))))

  (define (import-session program path)
    (define records
      (call-with-port (open-file-input-port path (file-options) (buffer-mode block) (make-transcoder (utf-8-codec)))
        (lambda (in)
          (let loop ([found '()])
            (let ([line (get-line in)])
              (cond
                [(eof-object? line) (list->vector (reverse found))]
                [(string=? line "") (loop found)]
                [else (loop (cons (string->json line) found))]))))))
    (define id (random-id))
    (let ([connection (start program)])
      (engine:call connection "import" (object (field "session" id) (field "records" records)))
      (engine:hang-up! connection)
      (printf "~a\n" id)))

  (define (update)
    (define all (update-plugins! (data-folder)))
    (define (short commit) (substring commit 0 10))
    (define news (filter (lambda (p) (and (string? (caddr p)) (not (string=? (cadr p) (caddr p))))) all))
    (for-each
      (lambda (p)
        (define-values (url before now) (apply values p))
        (cond
          [(condition? now) (say (condition-text now))]
          [(string=? before now) (printf "~a has nothing new\n" url)]
          [else (printf "~a: ~a, before ~a\n" url (short now) (short before))]))
      all)
    (when (null? all) (printf "init.ss uses no plugins of others.\n"))
    (when (pair? news) (printf "chai restart begins to use them, but for those that init.ss holds at a commit.\n"))
    (when (exists (lambda (p) (condition? (caddr p))) all) (exit 1)))

  (define (run program arguments)
    (define (is? . words) (equal? arguments words))
    (cond
      [(is? "start") (start-and-tell program)]
      [(is? "stop") (unless (stop #f) (say "Chai does not run."))]
      [(is? "stop" "--now") (unless (stop #t) (say "Chai does not run."))]
      [(is? "restart") (stop #f) (start-and-tell program)]
      [(is? "restart" "--now") (stop #t) (start-and-tell program)]
      [(is? "list") (show-sessions)]
      [(and (= (length arguments) 2) (string=? (car arguments) "export")) (export-session (cadr arguments))]
      [(and (= (length arguments) 2) (string=? (car arguments) "import")) (import-session program (cadr arguments))]
      [(is? "update") (update)]
      [(is? "serve") (exit (serve))]
      [(or (is? "version") (is? "--version")) (printf "chai ~a\n" program-version)]
      [(or (is? "help") (is? "--help")) (display usage)]
      [else (display usage (console-error-port)) (exit 2)]))

  ;; PROGRAM is the path of this program.
  (define (main program . arguments)
    (guard (c [(and (i/o-write-error? c) (not (equal? arguments '("serve")))) (exit 1)]
              [#t (say (string-append "chai: " (condition-text c))) (exit 2)])
      (run program arguments)
      (flush-output-port (current-output-port))
      (exit 0))))
