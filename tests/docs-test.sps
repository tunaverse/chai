(import (chezscheme) (test) (support) (scripted) (chai engine) (chai plugin) (only (ai) tool-name) (only (ai format) request-tools)
  (only (chai engine system) path-join ensure-folder! remove-tree! random-id)
  (only (chai engine core) engine-registry)
  (only (chai engine registry) call-with-registry find-registered hook-procedure))

;; Outside every project, as this one could be in some.
(define folder (path-join "/var/tmp" (string-append "chai-test-" (random-id))))
(define (at . names) (apply path-join folder names))

(define (write! path text)
  (ensure-folder! (path-parent path))
  (call-with-output-file path (lambda (out) (display text out)) 'truncate))

;; (NAME . TEXT) of each block of Scheme in the page.
(define examples
  (call-with-input-file "docs/plugins.md"
    (lambda (in)
      (define (after prefix line)
        (and (>= (string-length line) (string-length prefix)) (string=? (substring line 0 (string-length prefix)) prefix)
             (substring line (string-length prefix) (string-length line))))
      (let loop ([found '()])
        (let ([line (get-line in)])
          (cond
            [(eof-object? line) (reverse found)]
            [(after "```scheme " line)
             => (lambda (name)
                  (let block ([text '()])
                    (let ([line (get-line in)])
                      (if (string=? line "```")
                          (loop (cons (cons name (apply string-append (map (lambda (l) (string-append l "\n")) (reverse text)))) found))
                          (block (cons line text))))))]
            [(after "```scheme" line) (error 'docs "an example without a name, which no test runs")]
            [else (loop found)]))))))
(define (example name) (cdr (or (assoc name examples) (error 'docs "there is no such example" name))))

(define (replaced text old new)
  (let ([n (string-length text)] [m (string-length old)])
    (let loop ([i 0])
      (cond
        [(> (+ i m) n) (error 'docs "the example has no such text" old)]
        [(string=? (substring text i (+ i m)) old)
         (string-append (substring text 0 i) new (substring text (+ i m) n))]
        [else (loop (+ i 1))]))))

;; A repository of FILES, each (NAME . TEXT), and its commit.
(define (repository! name files)
  (define repository (at "repositories" name))
  (for-each (lambda (f) (write! (path-join repository (car f)) (cdr f))) files)
  (unless (eqv? 0 (system (format "cd '~a' && git init -q -b main && git add -A && git -c user.name=a -c user.email=a@b commit -q -m x && git rev-parse HEAD > ../~a.head" repository name)))
    (error 'docs "git failed"))
  (values (string-append "file://" repository) (call-with-input-file (at "repositories" (string-append name ".head")) get-line)))

(define (copy! from to)
  (write! to (call-with-input-file from get-string-all)))

;; The settings folder of a user who has the examples, and Chai's plugins that
;; they need, with a home of the test's own.
(define (write-examples!)
  (putenv "HOME" (at "home"))
  (putenv "XDG_CONFIG_HOME" (at "home/.config"))
  (for-each (lambda (name) (write! (at name) (example name)))
    '("weather.ss" "guard.ss" "todo.ss" "checks.ss" "wording/src/wording.sls" "wording/plugin.ss" "cheer.ss" "shouting/plugin.ss"))
  (for-each (lambda (name) (copy! (format "plugins/~a/plugin.ss" name) (at "own" name "plugin.ss"))) '("bash" "files" "search"))
  (let-values ([(url commit)
                (repository! "chez-shouting"
                  '(("src/shouting.sls" . "(library (shouting) (export very-loud) (import (chezscheme)) (define (very-loud text) (string-append (string-upcase text) \"!!!\")))")))])
    (write! (at "shouting/chai.manifest")
      (replaced (replaced (example "shouting/chai.manifest") "https://github.com/someone/chez-shouting.git" url)
        "0000000000000000000000000000000000000000" commit)))
  (let-values ([(url commit) (repository! "chai-todo" (list (cons "plugin.ss" (example "todo.ss"))))])
    (write! (at "init.ss") (replaced (example "init.ss") "https://github.com/someone/chai-todo" url))))

(define (load-own! . names)
  (for-each (lambda (name) (load-plugin (at "own" name "plugin.ss"))) names))
(define (load-example! name) (parameterize ([source-directories (list folder)]) (load-plugin name)))

;; PROCEDURE gets an engine that has loaded what USE! loads, a session in a
;; folder of its own, and the script.
(define (with-examples lines use! procedure)
  (let ([script (make-script lines)] [work (at (random-id))])
    (ensure-folder! work)
    (call-with-engine folder (scripted-plugins script use!)
      (lambda (engine)
        (let ([s (create-session! engine work)])
          (check-equal? #f (get (session-state engine s) "failed-plugins"))
          (procedure engine s script work))))))

(define (answers engine s) (map caddr (results engine s)))

(define (run-docs)
  (test "a tool in ten lines"
    (with-examples '(("go" ((call "weather" ("place" . "Oslo"))) "end")) (lambda () (load-example! "weather.ss"))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("sunny in Oslo\n") (answers engine s)))))

  (test "a hook and a setting keep a file from being written"
    (with-examples '(("go" ((call "write" ("path" . "Makefile") ("content" . "x")) (call "write" ("path" . "other") ("content" . "x"))) "end"))
      (lambda () (load-own! "files") (load-example! "guard.ss"))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("denied" "done") (sort string<? (outcomes engine s)))
        (check-equal? '(#f #t) (map (lambda (name) (file-exists? (path-join work name))) '("Makefile" "other"))))))

  (test "a list kept with the session, about which the model is asked once more"
    (with-examples '(("go" ((call "todo" ("items" . #((("text" . "a") ("done" . #f)))))) "end") ("Your list" "end"))
      (lambda () (load-example! "todo.ss"))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("1 items") (answers engine s))
        (check (exists (lambda (text) (contains? text "Your list still has 1 open items"))
                 (map (lambda (request) (format "~s" (shown request))) (script-requests script)))))))

  (test "a method that begins work, whose end starts a turn"
    (with-examples '() (lambda () (load-own! "bash") (load-example! "checks.ss"))
      (lambda (engine s script work)
        (write! (path-join work "Makefile") "test:\n\t@echo all is well\n")
        (call-with-registry (engine-registry engine)
          (lambda () ((hook-procedure (find-registered (engine-registry engine) 'method "checks/run")) (list (cons "session" s)))))
        (eventually "the turn after the work ends" (lambda () (pair? (bodies engine s "turn-ended"))))
        (check (contains? (format "~s" (bodies engine s "work-ended")) "all is well")))))

  (test "libraries of a plugin, imported by it and by one listed after it, in init.ss with the rest"
    (with-examples '(("go" ((call "shout" ("text" . "hi")) (call "weather" ("place" . "Rome"))) "end"))
      (lambda ()
        (load-own! "files" "search")
        (parameterize ([source-directories (list folder)]) (load-code "init.ss")))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("HI!" "sunny in Rome\n") (answers engine s))
        (check (member "BE KIND!" (sections-of (last-body engine s "context-opened"))))
        (check (not (member "grep" (map tool-name (request-tools (car (script-requests script))))))))))

  (test "a library named by a manifest"
    (with-examples '(("go" ((call "yell" ("text" . "hi"))) "end")) (lambda () (load-example! "shouting/plugin.ss"))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("HI!!!") (answers engine s))))))

(dynamic-wind write-examples! run-docs (lambda () (remove-tree! folder)))
