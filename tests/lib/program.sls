;;; Chai's own plugins, over a home of the test's own, with commands that are
;;; only noted.
(library (program)
  (export program-plugins with-projects ran forget-ran! put! home-of-test settings-of allowed-file)
  (import (chezscheme) (support) (scripted) (chai plugin) (only (chai engine system) path-join ensure-folder!)
    (chai rules) (chai agents) (chai projects) (chai prompt) (chai skills) (chai context-files) (chai tools files) (chai tools search) (chai tools ask) (chai tools subagent)
    (only (chai engine registry) run-plugin!))

  (define (put! path text)
    (ensure-folder! (path-parent path))
    (call-with-output-file path (lambda (out) (display text out)) 'truncate))

  (define (home-of-test folder) (path-join folder "home"))
  (define (settings-of folder) (path-join (home-of-test folder) ".config/chai"))
  (define (allowed-file folder) (path-join (settings-of folder) "allowed.rules"))

  (define commands '())
  (define mutex (make-mutex))
  (define (ran) (with-mutex mutex (reverse commands)))
  (define (forget-ran!) (with-mutex mutex (set! commands '())))

  (define noted-bash
    (make-agent-tool "bash" "" '(("type" . "object"))
      (lambda (call)
        (with-mutex mutex (set! commands (cons (call-argument call "command") commands)))
        (done "ran"))
      #f #f '((touches (action . bash) (commands "command")))))

  ;; ADD is called last, as init.ss is.
  (define (program-plugins folder script add)
    (define home (home-of-test folder))
    (scripted-plugins script
      (lambda ()
        (for-each register-tool! (list noted-bash read-tool edit-tool write-tool grep-tool find-tool ls-tool ask-tool subagent-tool))
        (add-rules! (allowed-file folder) home)
        (register-prompt-section! "identity" identity)
        (add-agents! (path-join (settings-of folder) "agents"))
        (set-default-settings! '((agent . "chai") (mode . "allow")))
        (add))))

  ;; To be called by ADD, for a folder that is in none with a project of its
  ;; own.
  (define (with-projects folder)
    (run-plugin! "projects" #f #t (lambda () (add-projects! (home-of-test folder))))
    (add-skills! '() trusted-projects)))
