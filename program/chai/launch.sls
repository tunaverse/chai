(library (chai launch)
  (export launch)
  (import (except (chezscheme) process) (process) (host) (chai places))

  (define linux? (not (memq (machine-type) '(ta6osx tarm64osx))))

  (define c-umask (begin (load-shared-object #f) (foreign-procedure "umask" (int) int)))
  (define (own-umask)
    (let ([mask (c-umask 0)])
      (c-umask mask)
      mask))

  (define (variable-name? name)
    (for-all
      (lambda (c)
        (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\_)))
      (string->list name)))

  ;; systemd gives each of its services its own.
  (define of-the-service
    '("INVOCATION_ID" "JOURNAL_STREAM" "NOTIFY_SOCKET" "SYSTEMD_EXEC_PID" "MANAGERPID" "MAINPID"
      "LISTEN_FDS" "LISTEN_PID" "LISTEN_FDNAMES" "WATCHDOG_USEC" "WATCHDOG_PID" "_"))

  (define (run program . arguments)
    (guard (c [(system-error? c) #f]) (run-process program arguments #f (process-options [stdin 'null]))))
  (define (succeeded? result) (and result (exit-status-success? (process-result-status result))))

  (define (names-in text)
    (define (name-in line)
      (let loop ([i 0])
        (if (or (= i (string-length line)) (char=? (string-ref line i) #\=)) (substring line 0 i) (loop (+ i 1)))))
    (call-with-port (open-input-string text)
      (lambda (in)
        (let loop ([names '()])
          (let ([line (get-line in)]) (if (eof-object? line) names (loop (cons (name-in line) names))))))))

  ;; Only the names, as other users can read a command's arguments, and a
  ;; variable may hold a key. A service also gets those that systemd itself
  ;; has, such as another XDG_CONFIG_HOME, unless it is told not to. LANG has
  ;; to come before LANGUAGE there: systemd has a name take the place of an
  ;; earlier one that begins with it.
  (define (environment-arguments)
    (define own
      (filter (lambda (name) (and (variable-name? name) (not (member name of-the-service)))) (map car (environment-variables))))
    (define of-systemd
      (let ([result (run "systemctl" "--user" "show-environment")])
        (if (succeeded? result) (filter variable-name? (names-in (utf8->string (process-result-stdout result)))) '())))
    (append
      (map (lambda (name) (string-append "--setenv=" name)) own)
      (map (lambda (name) (string-append "--property=UnsetEnvironment=" name))
        (sort string<? (remp (lambda (name) (or (string=? name "") (member name own))) of-systemd)))))

  ;; A service of the user's, so that it is not in the unit of whoever starts
  ;; it, whose end would be its own, and is started again after a crash.
  ;; KillMode, as commands outlive the engine. A new name each time, since a
  ;; command that still runs keeps the old one in use.
  (define (launch-service program)
    (define unit
      (format "chai-~a-~a" (time-second (current-time 'time-utc)) (get-process-id)))
    (define (property name value) (format "--property=~a=~a" name value))
    (and linux? (set-variable "XDG_RUNTIME_DIR")
         (succeeded?
           (apply run "systemd-run"
             (append
               (list "--user" "--quiet" "--collect" (string-append "--unit=" unit)
                 "--description=chai" (property "Restart" "on-failure")
                 (property "RestartSec" "100ms") (property "RestartPreventExitStatus" "2 3")
                 (property "KillMode" "process") (property "OOMPolicy" "continue")
                 (property "UMask" (format "~4,'0o" (own-umask)))
                 (property "WorkingDirectory" "/")
                 (property "StandardOutput" (string-append "append:" (log-path)))
                 (property "StandardError" (string-append "append:" (log-path))))
               (environment-arguments) (list program "serve"))))
         (lambda ()
           (let ([result (run "systemctl" "--user" "is-active" unit)])
             (and result
                  (member (utf8->string (process-result-stdout result)) '("active\n" "activating\n"))
                  #t)))))

  (define (launch-process program)
    (let ([log (open-file-output-port (log-path) (file-options no-fail no-truncate append)
                 (buffer-mode none))])
      (let ([p (spawn-process program '("serve")
                 (process-options [new-session #t] [directory "/"] [stdin 'null] [stdout log]
                   [stderr 'stdout]))])
        (close-port log)
        (lambda () (not (process-status p))))))

  ;; Gives a procedure that tells whether what it started still runs.
  (define (launch program) (or (launch-service program) (launch-process program))))
