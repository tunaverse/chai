(library (chai main)
  (export main)
  (import (chezscheme) (json) (ai) (only (ai format)) (chai engine) (chai plugin) (chai engine json)
    (chai engine apart) (process)
    (only (chai engine system) path-join ensure-folder! pause! monotonic-milliseconds lock-file! random-id remove-tree!)
    (only (chai manager) update-plugins! plugin-store plugin-trial) (only (chai engine rpc) program-version)
    (only (chai engine registry) make-registry call-with-registry run-plugin! check-defaults! failed-plugins plugin-name plugin-from plugin-problem)
    (only (chai engine opening) start-engine!)
    (only (chai engine store) open-store close-store! storage)
    (only (chai engine storage) storage-trouble? stored-session-exists? stored-session-list stored-records)
    (only (chai engine tree) record->json) (chai places) (chai launch) (prefix (chai client) engine:))

  (define usage
    "usage: chai start          connect to Chai, or start it, and print its socket
       chai stop [--now]    let replies finish, or cut them, and stop; commands go on
       chai restart [--now]
       chai list            the sessions, the last active first
       chai export SESSION  a session's records, one JSON object on a line
       chai import FILE     makes a session of what export wrote, and prints its id
       chai accounts        what plugins can sign in to, and as whom they are
       chai sign-in NAME [ACCOUNT]
       chai sign-out NAME [ACCOUNT]
       chai update          fetches what is new of the plugins that init.ss uses
       chai version
")

  (define (say text)
    (display text (console-error-port))
    (newline (console-error-port)))

  ;; A plugin imports only libraries of those before it, and the prompt's
  ;; sections come in this order. Without rules, or the question whether a
  ;; project is trusted, what the user has forbidden could run.
  (define (add-own!)
    (define-syntax plugin
      (syntax-rules (required)
        [(_ name [required] body ...) (run-plugin! name #f #t (lambda () body ...))]
        [(_ name body ...) (run-plugin! name #f #f (lambda () body ...))]))
    (plugin "keys" (include "plugins/keys/plugin.ss"))
    (plugin "bash" (include "plugins/bash/plugin.ss"))
    (plugin "files" (include "plugins/files/plugin.ss"))
    (plugin "rules" [required] (include "plugins/rules/plugin.ss"))
    (plugin "search" (include "plugins/search/plugin.ss"))
    (plugin "ask" (include "plugins/ask/plugin.ss"))
    (plugin "prompt" (include "plugins/prompt/plugin.ss"))
    (plugin "context-files" (include "plugins/context-files/plugin.ss"))
    (plugin "agents" (include "plugins/agents/plugin.ss"))
    (plugin "subagents" (include "plugins/subagents/plugin.ss"))
    (plugin "projects" [required] (include "plugins/projects/plugin.ss"))
    (plugin "skills" (include "plugins/skills/plugin.ss"))
    (plugin "compaction" (include "plugins/compaction/plugin.ss")))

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
    ;; The program holds its own libraries, and a plugin is not to find one
    ;; where Chai happens to have been started.
    (library-directories '())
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
                      (error #f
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
                   (error #f (string-append "Chai did not start. Its log is " (log-path))))]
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
          (error #f "there is no such session" id))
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

  ;; What others wrote could have a terminal do more than show it.
  (define (shown text)
    (list->string (map (lambda (c) (if (memq (char-general-category c) '(cc cf zl zp)) #\space c)) (string->list text))))

  ;; PROCEDURE gets a connection to a Chai that runs, as only that has plugins.
  (define (with-plugins program procedure)
    (let ([connection (start program)])
      (say-failed! (engine:failed-plugins connection))
      (procedure connection)
      (engine:hang-up! connection)))

  ;; A trusted project's plugins count only for its folder.
  (define (folder-here) (field "folder" (current-directory)))

  (define (show-accounts program)
    (define (show-account name)
      (lambda (a)
        (printf "~a  ~a~@[  ~a~]~@[  (~a)~]\n" (padded name) (shown (json-ref a "name"))
          (let ([description (json-ref a "description")]) (and description (shown description)))
          (let ([problem (json-ref a "problem")]) (and problem (shown problem))))))
    (with-plugins program
      (lambda (connection)
        (define all (items (json-ref (engine:call connection "accounts" (folder-here)) "accounts")))
        (when (null? all) (printf "No plugin has anything to sign in to.\n"))
        (for-each
          (lambda (entry)
            (define name (json-ref entry "name"))
            (define accounts (items (json-ref entry "accounts")))
            (cond
              [(json-ref entry "problem") => (lambda (problem) (printf "~a  not known: ~a\n" (padded name) (shown problem)))]
              [(null? accounts) (printf "~a  not signed in\n" (padded name))]
              [else (for-each (show-account name) accounts)]))
          all))))

  ;; The terminal is read on a thread of its own, as the page can have the
  ;; answer before its user types anything.
  (define (sign-in program name account)
    (define id (random-id))
    (define (give-what-is-typed! connection)
      (let loop ()
        (let ([line (get-line (console-input-port))])
          (unless (eof-object? line)
            (engine:ask! connection "answer-sign-in" (object (field "id" id) (field "text" line)))
            (loop)))))
    (define (show params)
      (define code (json-ref params "code"))
      (printf "Open this address:\n\n  ~a\n\n" (json-ref params "address"))
      (if code
          (printf "and type this code there: ~a\n" (shown code))
          (printf "If you are given a code there, or end at a page that does not load, paste the code or that page's address here.\n"))
      (flush-output-port (current-output-port))
      (not code))
    (with-plugins program
      (lambda (connection)
        (engine:call connection "sign-in" (object (folder-here) (field "id" id) (field "name" name) (optional "account" account)))
        (let loop ([reading? #f])
          (let* ([news (engine:next-news connection)] [params (json-ref news "params")])
            (case (json-ref news "method")
              [("sign-in-shown")
               (let ([pasted? (show params)])
                 (when (and pasted? (not reading?))
                   (fork-thread (lambda () (guard (c [#t (void)]) (give-what-is-typed! connection)))))
                 (loop (or reading? pasted?)))]
              [("signed-in")
               (let ([problem (json-ref params "problem")])
                 (when problem (error #f (string-append "not signed in: " (shown problem)))))
               (printf "Signed in to ~a~@[ as ~a~].\n" name (let ([account (json-ref params "account")]) (and account (shown account))))]
              [else
               (when (json-ref news "error") (say (shown (json-ref news "error" "message"))))
               (loop reading?)]))))))

  (define (sign-out program name account)
    (with-plugins program
      (lambda (connection)
        (define result (engine:call connection "sign-out" (object (folder-here) (field "name" name) (optional "account" account))))
        (printf "Signed out of ~a, account ~a.\n" name (shown (json-ref result "account"))))))

  ;; (FROM . WHY) of each plugin that does not load when the one at URL is at
  ;; COMMIT. It is tried in a process of its own, as what is loaded stays.
  (define (try program url commit)
    (define result (run-process program (list "try" url commit) #f (process-options [stdin 'null])))
    (define out (utf8->string (process-result-stdout result)))
    (unless (exit-status-success? (process-result-status result))
      (error #f (string-append "it could not be tried: " (utf8->string (process-result-stderr result)))))
    (map (lambda (f) (cons (json-ref f "from") (json-ref f "problem"))) (items (json-ref (string->json (last-line out)) "failed"))))
  (define (last-line text)
    (let loop ([in (open-input-string text)] [last ""])
      (let ([line (get-line in)])
        (if (eof-object? line) last (loop in line)))))

  ;; The engine is one of its own, as another can have the sessions.
  (define (try-plugin url commit)
    (define folder (path-join (data-folder) (string-append "trial-" (random-id))))
    (define registry (make-registry))
    (define failed '())
    (define (note! from why) (set! failed (cons (object (field "from" from) (field "problem" why)) failed)))
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([library-directories '()] [plugin-store (data-folder)] [plugin-trial (cons url commit)])
          (close-engine
            (start-engine! folder registry
              (lambda ()
                (let ([problem (load-plugins! registry)])
                  (when problem (note! "init.ss" problem))
                  (for-each (lambda (p) (note! (or (plugin-from p) (plugin-name p)) (plugin-problem p))) (failed-plugins registry))
                  problem)))
            0)))
      (lambda () (remove-tree! folder)))
    (printf "\n~a\n" (json->string (object (field "failed" (list->vector (reverse failed)))))))

  (define (update program)
    (define all (update-plugins! (data-folder) (lambda (url commit) (try program url commit))))
    (define (short commit) (substring commit 0 10))
    (for-each
      (lambda (p)
        (define-values (url before now why) (apply values p))
        (cond
          [why (say (format "~a: ~a" url why))]
          [(string=? before now) (printf "~a has nothing new\n" url)]
          [else (printf "~a: ~a, before ~a\n" url (short now) (short before))]))
      all)
    (when (null? all) (printf "init.ss uses no plugins of others without naming a commit.\n"))
    (when (exists (lambda (p) (not (string=? (cadr p) (caddr p)))) all) (printf "chai restart begins to use them.\n"))
    (when (exists cadddr all) (exit 1)))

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
      [(is? "update") (update program)]
      [(is? "accounts") (show-accounts program)]
      [(and (memv (length arguments) '(2 3)) (string=? (car arguments) "sign-in"))
       (sign-in program (cadr arguments) (and (pair? (cddr arguments)) (caddr arguments)))]
      [(and (memv (length arguments) '(2 3)) (string=? (car arguments) "sign-out"))
       (sign-out program (cadr arguments) (and (pair? (cddr arguments)) (caddr arguments)))]
      [(and (= (length arguments) 3) (string=? (car arguments) "try")) (try-plugin (cadr arguments) (caddr arguments))]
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
