#!chai
(plugin start)
(import (plugins starting) (plugins))

(define (%starts? text start)
  (let ([n (string-length start)]) (and (>= (string-length text) n) (string=? (substring text 0 n) start))))
(define (%configuration? argument) (%starts? argument "--config="))

(define (%check-configuration!)
  (let ([file (plugins:configuration-file)])
    (unless (file-exists? file)
      (fprintf (current-error-port) "chai: there is no ~a. Copy init.example.ss there, then run chai --install.\n" file)
      (exit 1))))

;; A command reads no more of the configuration than where its plugins are, so that it takes no part in what the Chai
;; that runs does.
(define (%run module name . arguments)
  (%check-configuration!)
  (plugins:reach! (list '(server start) module))
  (load-module! '(server start))
  (load-module! module)
  ((eval 'server/start:command! (environment '(server start)))
   (lambda () (apply (eval name (environment module)) arguments))))

(define (%client arguments)
  (let ([words (remp %configuration? arguments)])
    ;; The client takes one session at most, so more words are a plugin's command: COMMAND PLUGIN [ARGUMENT]...
    (if (and (pair? words) (pair? (cdr words)))
        (let ([plugin (string->symbol (cadr words))])
          ;; The command says its own failures, so what gets here is that there is none to run.
          (guard (c [#t (fprintf (current-error-port) "chai: the plugin ~a gives no command: " plugin)
                        (display-condition c (current-error-port))
                        (newline (current-error-port))
                        (exit 1)])
            (apply %run (list plugin 'command) (string->symbol (format "~a/command:run" plugin)) (car words)
              (cddr words))))
        (%run '(server client) 'server/client:run words))))
(define (%start arguments) (%run '(server start) 'server/start:start!))
(define (%stop arguments) (%run '(server start) 'server/start:stop! (remp %configuration? arguments)))
(define (%service arguments) (%run '(server service) 'server/service:run (remp %configuration? arguments)))
(define (%serve arguments)
  (%check-configuration!)
  (plugins:load-configuration!)
  (suspend (lambda (resume) (void))))

;; Without a command or a flag, what is typed names a session for the client.
(unless (exists (lambda (a)
                  (or (member a '("start" "stop" "serve" "service")) (and (%starts? a "-") (not (%configuration? a)))))
                (cdr (command-line)))
  (command-line (cons* (car (command-line)) "--client" (cdr (command-line)))))

(plugins/starting:run!
  (list
    (list "--client"
      "  [SESSION]             talk with Chai about SESSION, starting Chai first when it does not run
  COMMAND PLUGIN [ARG]  run a command that a plugin gives, such as a sign-in\n" %client)
    (list "start"
      "  start                 start Chai in the background unless it runs, and return once it answers\n" %start)
    (list "stop"
      "  stop [now]            end Chai after the replies that come in, or at once; commands go on\n" %stop)
    (list "serve" "  serve                 run Chai here, in the foreground\n" %serve)
    (list "service" "  service install       start Chai when you log in, and again when it ends or stops answering
  service remove        take that back; a Chai that runs goes on\n" %service)))
