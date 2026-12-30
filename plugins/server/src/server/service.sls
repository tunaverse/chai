#!chai
(plugin (server service))
(import (chai) (timers) (sessions places) (server start))
(import (except (process) &system-error))

;; The service is a job that looks at Chai every half minute and at login: it starts one when none runs, and ends one
;; that has stopped answering. Chai is never the service manager's own process, so removing the job leaves it running.

(define %name "chai-check")
(define %label "org.tunaverse.chai")
(define (%mac?) (and (memq (machine-type) '(a6osx ta6osx arm64osx tarm64osx)) #t))
(define (%home) (or (getenv "HOME") (errorf #f "HOME is not set")))
(define (%unit kind)
  (let ([config (getenv "XDG_CONFIG_HOME")])
    (format "~a/systemd/user/~a.~a"
      (if (and config (not (string=? config ""))) config (string-append (%home) "/.config")) %name kind)))
(define (%agent) (format "~a/Library/LaunchAgents/~a.plist" (%home) %label))
(define (%domain) (format "gui/~a" ((foreign-procedure "geteuid" () unsigned-32))))

(define (%escaped text replacements)
  (apply string-append (map (lambda (c) (cond [(assv c replacements) => cdr] [else (string c)])) (string->list text))))
(define (%quoted text) (string-append "\"" (%escaped text '((#\\ . "\\\\") (#\" . "\\\"") (#\% . "%%"))) "\""))
(define (%xml text) (%escaped text '((#\& . "&amp;") (#\< . "&lt;") (#\> . "&gt;"))))

;; What says where Chai's files are. The rest the user's login shell gives, and a file that others can read should not hold
;; what that may have, such as a key.
(define (%environment)
  (filter (lambda (e) (member (car e) '("CHAI_STORE" "CHAI_COMPILED" "XDG_CONFIG_HOME" "XDG_DATA_HOME" "XDG_CACHE_HOME")))
    (server/start:environment)))

;; (file . what it holds) of each file of the service.
(define (%files)
  (define command (server/start:command "service" "check"))
  (if (%mac?)
      (list (cons (%agent)
              (format "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">
<plist version=\"1.0\"><dict>
<key>Label</key><string>~a</string>
<key>ProgramArguments</key><array>~{<string>~a</string>~}</array>
<key>EnvironmentVariables</key><dict>~{~a~}</dict>
<key>RunAtLoad</key><true/>
<key>StartInterval</key><integer>30</integer>
<key>AbandonProcessGroup</key><true/>
<key>StandardOutPath</key><string>~a</string>
<key>StandardErrorPath</key><string>~a</string>
</dict></plist>
" %label (map %xml command)
                (map (lambda (e) (format "<key>~a</key><string>~a</string>" (car e) (%xml (cdr e)))) (%environment))
                (%xml (log-path)) (%xml (log-path)))))
      (list (cons (%unit "service")
              (format "[Unit]
Description=Starts Chai, and ends one that has stopped answering

[Service]
Type=oneshot
TimeoutStartSec=300
ExecStart=~{~a~^ ~}
KillMode=process
~{Environment=~a
~}" (map %quoted command) (map (lambda (e) (%quoted (format "~a=~a" (car e) (cdr e)))) (%environment))))
            (cons (%unit "timer") "[Unit]
Description=Looks at Chai every half minute

[Timer]
OnActiveSec=0
OnUnitActiveSec=30
AccuracySec=5

[Install]
WantedBy=timers.target
"))))

(define (%run! program . arguments)
  (let-values ([(ok? said) (apply server/start:run program arguments)])
    (unless ok? (errorf #f "~a ~{~a~^ ~} failed: ~a" program arguments said))))

(define (install!)
  "Starts Chai now and when the user logs in, and again when it ends or stops answering."
  (make-folders! (data-folder))
  (let ([files (%files)])
    (for-each
      (lambda (file)
        (make-folders! (path-parent (car file)))
        (call-with-output-file (car file) (lambda (out) (put-string out (cdr file))) 'replace))
      files)
    (cond
      [(%mac?)
       ;; One that is loaded already would keep what it was loaded with.
       (server/start:run "launchctl" "bootout" (format "~a/~a" (%domain) %label))
       (%run! "launchctl" "bootstrap" (%domain) (%agent))]
      [else
       (%run! "systemctl" "--user" "daemon-reload")
       (%run! "systemctl" "--user" "enable" (string-append %name ".timer"))
       (%run! "systemctl" "--user" "restart" (string-append %name ".timer"))])
    (server/start:start! (server/start:login-environment))
    (printf "Chai now starts when you log in, and again when it ends or stops answering. Written:\n~{  ~a\n~}"
      (map car files))))

(define (remove!)
  "Takes back what install! did. A Chai that runs goes on."
  (if (%mac?)
      (server/start:run "launchctl" "bootout" (format "~a/~a" (%domain) %label))
      (server/start:run "systemctl" "--user" "disable" "--now" (string-append %name ".timer")))
  (for-each (lambda (file) (delete-file (car file))) (%files))
  (delete-file (%count-file))
  (delete-file (server/start:stopped-mark))
  (delete-file (server/start:refused-mark))
  (delete-file (server/start:refused-told-mark))
  (unless (%mac?) (server/start:run "systemctl" "--user" "daemon-reload"))
  (printf "Chai no longer starts by itself.\n"))

;; A computer that just woke, a long collection or a disk that is full can keep a sound Chai from one answer, so it
;; takes this many checks in a row, counted rather than timed, as the clock runs on while the computer sleeps.
(define %checks 5)
(define (%count-file) (string-append (data-folder) "/unanswered"))

;; The plugins that calls were in when Chai stopped, as tools notes them.
(define (%at-work)
  (let ([notes (string-append (data-folder) "/in-advice")])
    (if (file-directory? notes)
        (fold-right
          (lambda (name found)
            (if (string=? (path-extension name) "again")
                found
                (let ([plugin (call-with-input-file (string-append notes "/" name) get-line)])
                  (if (eof-object? plugin)
                      found
                      (cons (format "the plugin ~a on the call ~a" plugin name) found)))))
          '()
          (directory-list notes))
        '())))

(define (%log! message . arguments)
  (let ([line (apply format message arguments)])
    (printf "~a\n" line)
    (unless (%mac?)
      (call-with-port (open-file-output-port (log-path) (file-options no-fail no-truncate append) (buffer-mode none)
                        (native-transcoder))
        (lambda (out) (put-string out (string-append line "\n")))))))

;; Whether Chai refuses to start, which is said the first time it is seen.
(define (%refused?)
  (let ([mark (server/start:refused-mark)] [told (server/start:refused-told-mark)])
    (cond
      [(file-exists? mark)
       (%log! "Chai refuses to start, and is left alone until you start it: ~a" (call-with-input-file mark get-line))
       (rename-file mark told)
       #t]
      [else (file-exists? told)])))

(define (check!)
  "Starts Chai when none runs, unless it refuses to start. Ends one that has not answered several checks in a row; a
later check starts it again."
  (let-values ([(state holder) (server/start:probe 20)])
    (case state
      [(silent)
       (let* ([before (and (file-exists? (%count-file)) (call-with-input-file (%count-file) read))]
              [count (if (and (pair? before) (eqv? (car before) holder)) (+ (cdr before) 1) 1)])
         (cond
           [(not holder) (%log! "Chai does not answer, and the system does not say which process it is")]
           [(< count %checks)
            (call-with-output-file (%count-file) (lambda (out) (write (cons holder count) out)) 'replace)]
           [else
            (guard (c [(system-error? c) (%log! "Chai does not answer, and could not be ended")])
              (pid-signal! holder 9)
              (%log! "Chai did not answer ~a checks in a row, and was ended~{; at work was ~a~}" %checks (%at-work)))
            (delete-file (%count-file))]))]
      [(answers) (delete-file (%count-file))]
      [(none)
       (delete-file (%count-file))
       (unless (or (file-exists? (server/start:stopped-mark)) (%refused?))
         ;; A Chai that restarts is gone for a moment, and one started beside it then would take its place.
         (timers:sleep 2)
         (guard (c [(not (cancelled? c)) (unless (%refused?) (raise c))])
           (server/start:start! (server/start:login-environment))))])))

(define (run arguments)
  (cond
    [(equal? arguments '("install")) (install!)]
    [(equal? arguments '("remove")) (remove!)]
    [(equal? arguments '("check")) (check!)]
    [else (errorf #f "this is chai service install, or chai service remove")]))
