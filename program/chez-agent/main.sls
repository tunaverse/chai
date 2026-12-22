(library (chez-agent main)
  (export main)
  (import (chezscheme) (json) (ai) (agent) (agent plugin) (agent json) (agent apart)
    (only (agent errors) condition-text)
    (only (agent system) path-join ensure-folder! pause! monotonic-milliseconds lock-file!)
    (only (agent registry) make-registry call-with-registry registry-problem)
    (only (agent opening) start-agent!)
    (only (agent store) open-store close-store! storage)
    (only (agent storage) storage-trouble? stored-session-exists? stored-session-list stored-records)
    (only (agent tree) record->json) (chez-agent places) (chez-agent bash) (chez-agent files)
    (chez-agent conversing) (chez-agent instructions) (chez-agent background)
    (prefix (chez-agent client) agent:))

  (define usage
    "usage: chez-agent start          connect to the agent, or start it, and print its socket
       chez-agent stop [--now]    let replies finish, or cut them, and stop; commands go on
       chez-agent restart [--now]
       chez-agent list            the sessions, the last active first
       chez-agent export SESSION  a session's records, one JSON object on a line
")

  (define (say text)
    (display text (console-error-port))
    (newline (console-error-port)))

  (define (add-own!)
    (register-provider! "anthropic" (anthropic (key-from-variable "ANTHROPIC_API_KEY")))
    (register-provider! "openai" (openai (key-from-variable "OPENAI_API_KEY")))
    (for-each register-tool!
      (list bash-tool read-tool edit-tool write-tool ask-tool subagent-tool))
    (register-prompt-section! "introduction" introduction)
    (register-prompt-section! "AGENTS.md" (agents-files (settings-folder)))
    (register-prompt-section! "skills" (skills-list (skills-folders))))

  ;; The agent's own come first, so that init.ss can replace one. Whatever it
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
                (parameterize ([source-directories (list (settings-folder))]) (load-plugin init))))))))
    (cond
      [(eq? (car result) 'raised)
       (string-append "init.ss did not load: " (condition-text (cadr result)))]
      [(registry-problem registry)
       => (lambda (problem) (string-append "in the settings of init.ss, " problem))]
      [else #f]))

  (define idle-limit 600000)

  ;; 0 when it was stopped, and 3 when another runs already.
  (define (serve)
    (define folder (data-folder))
    (define (answered?)
      (let ([connection (agent:connect (socket-path))])
        (and connection (begin (agent:hang-up! connection) #t))))
    (define (open)
      (let ([registry (make-registry)])
        (cond
          [(start-agent! folder registry
             (lambda ()
               (let ([problem (load-plugins! registry)])
                 (when problem (say problem))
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
    (let ([agent (opened #f)])
      (cond
        [(not agent) 3]
        [else
         (let ([why (serve-agent! agent (socket-path) idle-limit)])
           (if (eq? why 'stop) (close-agent agent) (close-agent agent 0))
           0)])))

  ;; #f also for one that is about to end.
  (define (connected)
    (let ([connection (agent:connect (socket-path))])
      (and connection
           (guard (c [(agent:other-protocol? c)
                      (error 'chez-agent
                        (string-append (agent:refused-message c)
                          ", which this program does not. chez-agent restart puts this one in its place"))]
                     [(agent:ended? c) (agent:hang-up! connection) #f])
             (agent:hello connection)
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
                   (error 'chez-agent (string-append "the agent did not start. Its log is " (log-path))))]
              [(and (not told?) (> (- (monotonic-milliseconds) began) 5000))
               (say (string-append "Waiting for the agent. Its log is " (log-path)))
               (loop #t)]
              [else (pause! 20) (loop told?)])))))

  (define (start-and-tell program)
    (let ([connection (start program)])
      (when (agent:agent-problem connection) (say (agent:agent-problem connection)))
      (agent:hang-up! connection)
      (printf "~a\n" (socket-path))))

  (define (folder-free?)
    (let ([lock (lock-file! (path-join (data-folder) "lock"))])
      (and lock (begin (close-port lock) #t))))

  ;; False when there was none.
  (define (stop now?)
    (let ([connection (agent:connect (socket-path))])
      (and connection
           (begin
             (guard (c [(agent:ended? c) (void)])
               (agent:call connection "stop" (if now? (object (field "now" #t)) (object))))
             (agent:hang-up! connection)
             (let loop () (unless (folder-free?) (pause! 20) (loop)))
             #t))))

  ;; ASK gets a connection to the agent. When none runs, READ gets what it
  ;; saved, as starting one would have its unfinished turns go on.
  (define (ask-or-read ask read)
    (define folder (data-folder))
    (let loop ()
      (cond
        [(connected) => (lambda (connection) (ask connection) (agent:hang-up! connection))]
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

  (define (show-session s)
    (printf "~a  ~a  ~a  ~a  ~a\n" (json-ref s "session") (when-active (json-ref s "active"))
      (if (json-ref s "working") "working" "       ") (or (json-ref s "folder") "")
      (first-line (or (json-ref s "name") (json-ref s "first") ""))))

  (define all 1000000000)

  (define (show-sessions)
    (ask-or-read
      (lambda (connection)
        (vector-for-each show-session (json-ref (agent:call connection "list" (object)) "sessions")))
      (lambda (storage)
        (when storage
          (for-each show-session
            (map (lambda (row)
                   (append (list (cons "session" (vector-ref row 0)) (cons "active" (vector-ref row 2)))
                     (string->json (vector-ref row 4))))
                 (stored-session-list storage all #f #f)))))))

  (define (show-record record) (printf "~a\n" (json->string record)))

  (define (export-session id)
    (ask-or-read
      (lambda (connection)
        (agent:call connection "watch" (object (field "session" id)))
        ;; The first state comes once every record it follows from has.
        (let loop ()
          (let ([news (agent:next-news connection)])
            (case (json-ref news "method")
              [("record") (show-record (json-ref news "params" "record")) (loop)]
              [("state") (void)]
              [else (loop)]))))
      (lambda (storage)
        (unless (and storage (stored-session-exists? storage id))
          (error 'chez-agent "there is no such session" id))
        (for-each (lambda (row) (show-record (record->json row))) (stored-records storage id 0 all)))))

  (define (run program arguments)
    (define (is? . words) (equal? arguments words))
    (cond
      [(is? "start") (start-and-tell program)]
      [(is? "stop") (unless (stop #f) (say "No agent runs."))]
      [(is? "stop" "--now") (unless (stop #t) (say "No agent runs."))]
      [(is? "restart") (stop #f) (start-and-tell program)]
      [(is? "restart" "--now") (stop #t) (start-and-tell program)]
      [(is? "list") (show-sessions)]
      [(and (= (length arguments) 2) (string=? (car arguments) "export")) (export-session (cadr arguments))]
      [(is? "serve") (exit (serve))]
      [(or (is? "help") (is? "--help")) (display usage)]
      [else (display usage (console-error-port)) (exit 2)]))

  ;; PROGRAM is the path of this program.
  (define (main program . arguments)
    (guard (c [(and (i/o-write-error? c) (not (equal? arguments '("serve")))) (exit 1)]
              [#t (say (string-append "chez-agent: " (condition-text c))) (exit 2)])
      (run program arguments)
      (flush-output-port (current-output-port))
      (exit 0))))
