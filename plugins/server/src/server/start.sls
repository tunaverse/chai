#!chai
(plugin (server start))
(import (chai) (net) (net unix) (timers) (sessions places) (sessions conditions))
(import (except (process) &system-error))

(define (%contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? (substring text i (+ i n)) part) (loop (+ i 1)))))))

;; Whether the answer to a request came within SECONDS. Notices can come before it, which a Chai that answers nothing
;; sends.
(define (%answered? s seconds)
  (define end (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 seconds)))
  (let loop ([said ""])
    (let ([left (time-difference end (current-time 'time-monotonic))])
      (and (>= (time-second left) 0)
           (let ([got (socket-receive s 4096 (+ (time-second left) (/ (time-nanosecond left) 1000000000)))])
             (and (not (eof-object? got))
                  (let ([said (string-append said (bytevector->string got (make-transcoder (latin-1-codec))))])
                    (or (%contains? said "{\"answer\":") (loop said)))))))))

(define (probe seconds)
  "Two values: none when nothing listens on the socket, answers when a Chai answers within SECONDS, and else silent;
and, when silent, the process that listens, or #f where the system does not say."
  (let ([s (guard (c [(i/o-error? c) #f]) (unix-connect (socket-path)))])
    (if (not s)
        (values 'none #f)
        (let* ([answered? (guard (c [(i/o-error? c) #f])
                            (socket-send s (string->utf8 "{\"do\":\"hello\",\"number\":0}\n") seconds)
                            (%answered? s seconds))]
               [holder (and (not answered?)
                            (guard (c [(i/o-error? c) #f]) (unix-credentials-pid (unix-socket-peer-credentials s))))])
          (socket-close! s)
          (values (if answered? 'answers 'silent) holder)))))

(define (command! thunk)
  "Runs a command typed in a terminal, and says why when it fails. Gives the exit status."
  (guard (c [(not (cancelled? c)) (fprintf (current-error-port) "chai: ~a\n" (condition-text c)) 1])
    (thunk)
    0))

;; What a terminal, an editor or a service manager gives the programs under it says nothing of Chai's surroundings, and some
;; of it would have a command wait for somebody: an editor to be closed, or a key to be pressed.
(define %left-out
  '("TERM" "TERMINFO" "TERMCAP" "COLORTERM" "COLUMNS" "LINES" "STY" "WINDOW" "WINDOWID" "SHLVL" "PWD" "OLDPWD" "_" "PS1"
    "PS2" "EDITOR" "VISUAL" "GIT_EDITOR" "PAGER" "GIT_PAGER" "MANPAGER" "LS_COLORS" "VTE_VERSION" "GPG_TTY" "SSH_TTY"
    "INVOCATION_ID" "JOURNAL_STREAM" "NOTIFY_SOCKET" "SYSTEMD_EXEC_PID" "MANAGERPID" "MAINPID" "LISTEN_FDS" "LISTEN_PID"
    "LISTEN_FDNAMES" "WATCHDOG_USEC" "WATCHDOG_PID"))
(define %left-out-beginnings
  '("TERM_" "TMUX" "VSCODE_" "EMACS" "INSIDE_EMACS" "TUNA_" "NVIM" "VIM" "KITTY_" "ALACRITTY_" "WEZTERM_" "GHOSTTY_"
    "ITERM_" "KONSOLE_" "GNOME_TERMINAL_" "ZELLIJ" "HERDR_"))

(define (%starts? text start)
  (let ([n (string-length start)]) (and (>= (string-length text) n) (string=? (substring text 0 n) start))))

(define (%passed-on? name)
  (and (not (member name %left-out))
       (not (exists (lambda (start) (%starts? name start)) %left-out-beginnings))
       (> (string-length name) 0)
       (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_))) (string->list name))))

(define (environment)
  "What Chai gets of the environment of whoever starts it."
  (filter (lambda (variable) (%passed-on? (car variable))) (environment-variables)))

(define (%binding text)
  (let loop ([i 0])
    (cond
      [(= i (string-length text)) #f]
      [(char=? (string-ref text i) #\=) (cons (substring text 0 i) (substring text (+ i 1) (string-length text)))]
      [else (loop (+ i 1))])))

(define (login-environment)
  "What Chai gets of the environment of the user's login shell, for one that nobody's terminal starts. What says where
Chai's folders are is taken from this process."
  (define mark "chai environment:")
  (define own
    (filter (lambda (variable) (or (%starts? (car variable) "CHAI_") (%starts? (car variable) "XDG_"))) (environment)))
  (define (of-login text)
    (let loop ([i 0] [from 0] [found '()])
      (if (= i (string-length text))
          found
          (if (char=? (string-ref text i) #\nul)
              (let ([binding (%binding (substring text from i))])
                (loop (+ i 1) (+ i 1) (if (and binding (%passed-on? (car binding))) (cons binding found) found)))
              (loop (+ i 1) from found)))))
  (define said
    (guard (c [(spawn-error? c) ""])
      (utf8->string (process-result-stdout
                      (run-process (or (getenv "SHELL") "/bin/sh")
                        (list "-l" "-c" (format "printf '~a'; env -0" mark)))))))
  (let ([at (let loop ([i 0])
              (cond
                [(> (+ i (string-length mark)) (string-length said)) #f]
                [(string=? (substring said i (+ i (string-length mark))) mark) (+ i (string-length mark))]
                [else (loop (+ i 1))]))])
    (if at
        (append own
          (remp (lambda (variable) (assoc (car variable) own)) (of-login (substring said at (string-length said)))))
        (environment))))

(define (command . arguments)
  "This program, with the configuration it was given, and ARGUMENTS."
  (define flag "--config=")
  (define n (string-length flag))
  (define configurations
    (fold-right
      (lambda (a found)
        (if (and (> (string-length a) n) (string=? (substring a 0 n) flag))
            (let ([path (substring a n (string-length a))])
              (cons (string-append flag (if (path-absolute? path) path (string-append (current-directory) "/" path)))
                found))
            found))
      '()
      (cdr (command-line))))
  (cons (car (command-line)) (append configurations arguments)))

(define (run program . arguments)
  "Runs a program, and gives whether it succeeded and what it wrote."
  (guard (c [(spawn-error? c) (values #f (format "~a was not found" program))])
    (let ([result (run-process program arguments)])
      (values (exit-status-success? (process-result-status result))
        (string-append (utf8->string (process-result-stdout result)) (utf8->string (process-result-stderr result)))))))
(define (%succeeds? program . arguments) (let-values ([(ok? said) (apply run program arguments)]) ok?))
(define (%succeeds-with? environment program . arguments)
  (guard (c [(spawn-error? c) #f])
    (exit-status-success?
      (process-result-status (run-process program arguments #f (process-options [environment environment] [stdin 'pipe]))))))

(define (%log-size)
  (if (file-exists? (log-path)) (call-with-port (open-file-input-port (log-path)) port-length) 0))
(define (%log-since from)
  (if (> (%log-size) from)
      (call-with-port (open-file-input-port (log-path))
        (lambda (in)
          (set-port-position! in (max from (- (port-length in) 4000)))
          (bytevector->string (get-bytevector-all in)
            (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace)))))
      ""))

;; Each of these starts Chai and gives a procedure that tells whether it still runs, or #f when this way does not work
;; here.

;; A unit of its own, so that it is not in that of whoever starts it, whose end would be its end. KillMode, as commands
;; outlive Chai.
(define (%start-unit! given)
  (define name (format "chai-~a-~a.service" (time-second (current-time 'time-utc)) (get-process-id)))
  (and (not (memq (machine-type) '(a6osx ta6osx arm64osx tarm64osx)))
       (not (member (getenv "XDG_RUNTIME_DIR") '(#f "")))
       (apply %succeeds-with? given "systemd-run" "--user" "--quiet" "--collect" (string-append "--unit=" name)
         "--description=Chai"
         "--property=KillMode=process" "--property=OOMPolicy=continue" "--property=WorkingDirectory=/"
         ;; So that each command can have a control group of its own.
         "--property=Delegate=yes"
         (string-append "--property=StandardOutput=append:" (log-path))
         (string-append "--property=StandardError=append:" (log-path))
         (append
           ;; The names alone, as anyone can read a command's arguments.
           (map (lambda (e) (string-append "--setenv=" (car e))) given)
           ;; The service manager has variables of its own, which would send Chai to other folders than this client's.
           (map (lambda (name) (string-append "--property=UnsetEnvironment=" name))
             (remp (lambda (name) (assoc name given))
               '("XDG_CONFIG_HOME" "XDG_DATA_HOME" "XDG_CACHE_HOME" "CHAI_STORE" "CHAI_COMPILED")))
           (command "serve")))
       (lambda () (%succeeds? "systemctl" "--user" "is-active" "--quiet" name))))

(define (%start-process! given)
  (let ([log (open-file-output-port (log-path) (file-options no-fail no-truncate append) (buffer-mode none))]
        [command (command "serve")])
    (let ([p (spawn-process (car command) (cdr command)
               (process-options [new-session #t] [directory "/"] [environment given] [stdin 'null] [stdout log]
                 [stderr 'stdout]))])
      (close-port log)
      (lambda () (not (process-status p))))))

(define %most-seconds 120)

(define (%wait! running? from)
  (define (now) (time-second (current-time 'time-monotonic)))
  (define (fail! what) (errorf #f "~a. Its log ~a says:\n~a" what (log-path) (%log-since from)))
  (define began (now))
  (let loop ([ended #f])
    (let-values ([(state holder) (probe 2)])
      (unless (eq? state 'answers)
        (let ([ended (and (not (running?)) (or ended (now)))])
          (cond
            ;; What was started gave way to one that is starting, which is then waited for.
            [(and ended (> (- (now) ended) 3) (not (%contains? (%log-since from) "another Chai uses")))
             (fail! "Chai did not start")]
            [(> (- (now) began) %most-seconds) (fail! (format "Chai did not answer in ~a seconds" %most-seconds))]
            [else (timers:sleep 1/20) (loop ended)]))))))


(define (stopped-mark)
  "The file that says that the user stopped Chai, so that the service does not start it. It is gone at the next login."
  (string-append (or (getenv "XDG_RUNTIME_DIR") (getenv "TMPDIR") (data-folder)) "/chai-stopped"))

;; Chai leaves the first of these when it will not start for a reason that time does not mend, and the service renames it
;; to the second once it has said so.
(define (refused-mark) (string-append (data-folder) "/refused"))
(define (refused-told-mark) (string-append (data-folder) "/refused-told"))

(define (%runs?)
  (let-values ([(state holder) (probe 10)])
    (case state
      [(answers) #t]
      [(silent) (errorf #f "Chai runs but does not answer; its log is ~a" (log-path))]
      [else #f])))

(define start!
  (case-lambda
    [() (start! (environment))]
    [(given)
     "Starts Chai in the background unless one runs, with the environment GIVEN, and returns once it answers. Raises why it
does not. Call it in a task."
     (delete-file (stopped-mark))
     (delete-file (refused-mark))
     (delete-file (refused-told-mark))
     (unless (%runs?)
       (make-folders! (data-folder))
       ;; One at a time, so that two who start it at once start one.
       (let ([lock (open-file-output-port (string-append (data-folder) "/start-lock") (file-options no-fail no-truncate)
                     (buffer-mode none))])
         (let wait () (unless (= 0 (flock! (port-file-descriptor lock) 6)) (timers:sleep 1/20) (wait)))
         (unless (%runs?)
           (let ([from (%log-size)])
             (%wait! (or (%start-unit! given) (%start-process! given)) from)))
         (close-port lock)))]))

(define stop!
  (case-lambda
    [() (stop! '())]
    [(arguments)
     "Ends Chai as a restart does, after the replies that come in unless ARGUMENTS is (\"now\"). Commands go on."
     (unless (member arguments '(() ("now"))) (errorf #f "this is chai stop, or chai stop now"))
     (make-folders! (data-folder))
     (close-port (open-file-output-port (stopped-mark) (file-options no-fail)))
     (let ([s (guard (c [(i/o-error? c) #f]) (unix-connect (socket-path)))])
       (if (not s)
           (printf "Chai does not run.\n")
           (begin
             (socket-send s
               (string->utf8 (format "{\"do\":\"quit\",\"now\":~a,\"number\":0}\n" (if (null? arguments) "false" "true")))
               10)
             ;; It closes its connections as it ends.
             (let wait () (unless (eof-object? (socket-receive s 4096 90)) (wait)))
             (socket-close! s))))]))
