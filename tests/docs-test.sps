(import (chezscheme) (test) (support) (scripted) (login) (chai engine) (chai plugin) (only (ai) tool-name) (only (ai format) request-tools)
  (only (chai engine system) path-join ensure-folder! remove-tree! random-id)
  (only (chai engine core) engine-registry) (only (chai engine sign-ins) accounts-status sign-out!) (only (chai engine errors) condition-text)
  (only (chai engine registry) call-with-registry find-registered hook-procedure))

;; Outside every project, as this one could be in some.
(define folder (path-join "/var/tmp" (string-append "chai-test-" (random-id))))
(define (at . names) (apply path-join folder names))

(define (write! path text)
  (ensure-folder! (path-parent path))
  (call-with-output-file path (lambda (out) (display text out)) 'truncate))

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
    '("weather.ss" "guard.ss" "todo.ss" "checks.ss" "allowed.ss" "wording/src/wording.sls" "wording/plugin.ss" "cheer.ss" "shouting/plugin.ss"))
  (for-each (lambda (name) (copy! (format "plugins/~a/plugin.ss" name) (at "own" name "plugin.ss"))) '("bash" "files" "search" "rules"))
  (write! (at "curl") "#!/bin/sh\necho \"$@\" >> \"$0.sent\"\nwhile [ ! -e \"$0.answers\" ]; do sleep 0.02; done\n")
  (chmod (at "curl") #o755)
  (start-login!)
  (write! (at "login.ss")
    (replaced (replaced (replaced (example "login.ss") "https://login.example.com" (login-address)) "https://api.example.com" (login-address))
      "timeout 30000" "timeout 1500"))
  (write! (at "device.ss")
    (replaced (replaced (replaced (example "device.ss") "https://login.example.com" (login-address)) "(+ wait 5000)" "(+ wait 500)")
      "(+ wait 5000)" "(+ wait 500)"))
  (write! (at "notify.ss") (replaced (example "notify.ss") "\"curl\"" (format "~s" (at "curl"))))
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

  (test "a tool that had begun when Chai ended does nothing twice, and has the user look"
    (define (sent) (call-with-input-file (at "curl.sent") get-string-all))
    (define session #f)
    (with-examples '(("go" ((call "notify" ("text" . "hi"))) "end")) (lambda () (load-example! "notify.ss"))
      (lambda (engine s script work)
        (set! session s)
        (send! engine s "go")
        (eventually "it is sent" (lambda () (file-exists? (at "curl.sent"))))))
    (write! (at "curl.answers") "")
    (wait-for-folder folder)
    (with-examples '(("go" ((call "notify" ("text" . "hi"))) "end")) (lambda () (load-example! "notify.ss"))
      (lambda (engine s script work)
        (check-equal? 'waiting (wait engine session))
        (check-equal? '(("notify" "unknown" "Chai stopped while this was sent. Look whether it arrived: hi")) (results engine session))
        (check-equal? "-sS --fail --max-time 30 --data-raw hi https://example.com/hook\n" (sent))
        (say engine s "go")
        (check-equal? '("sent") (answers engine s)))))

  (test "a hook and a setting keep a file from being written, however its path is written"
    (define (writes . paths) `(("go" ,(map (lambda (path) `(call "write" ("path" . ,path) ("content" . "x"))) paths) "end")))
    (define (try paths use! expected)
      (with-examples (apply writes paths) use!
        (lambda (engine s script work)
          (say engine s "go")
          (check-equal? expected (sort string<? (outcomes engine s)))
          (check-equal? #f (file-exists? (path-join work "Makefile"))))))
    (define (use!) (load-own! "files") (load-example! "guard.ss"))
    (try '("Makefile" "./Makefile" "x/../Makefile" "other") use! '("denied" "denied" "denied" "done"))
    ;; What the user sets stands though the plugin is loaded after it.
    (try '("mine" "Makefile/../other") (lambda () (set-default-settings! '((protected . ("mine")))) (use!)) '("denied" "done"))
    (try '("other") (lambda () (set-default-settings! '((protected . ()))) (use!)) '("done")))

  (test "a list kept with the session, about which the model is asked once more"
    (with-examples '(("go" ((call "todo" ("items" . #((("text" . "a") ("done" . #f)))))) "end") ("Your list" "end"))
      (lambda () (load-example! "todo.ss"))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("1 items") (answers engine s))
        (check (exists (lambda (text) (contains? text "Your list still has 1 open items"))
                 (map (lambda (request) (format "~s" (shown request))) (script-requests script)))))))

  (test "a method that begins work, whose end starts a turn, once the user's settings allow it"
    (define (run-checks engine s)
      (call-with-registry (engine-registry engine)
        (lambda () ((hook-procedure (find-registered (engine-registry engine) 'method "checks/run")) (list (cons "session" s))))))
    (define (use!) (load-own! "bash" "rules") (load-example! "checks.ss"))
    (with-examples '() (lambda () (use!) (set-default-settings! '((mode . "ask"))))
      (lambda (engine s script work)
        (check (contains? (guard (c [#t (condition-text c)]) (run-checks engine s) "it began") "this needs the user's approval"))
        (check (contains? (get (last-body engine s "notice") "text") "This was not begun"))
        (check-equal? 0 (count-of "work-begun" engine s))))
    (with-examples '() (lambda () (use!) (parameterize ([source-directories (list folder)]) (load-code "allowed.ss")))
      (lambda (engine s script work)
        (write! (path-join work "Makefile") "test:\n\t@echo all is well\n")
        (run-checks engine s)
        (eventually "the turn after the work ends" (lambda () (pair? (bodies engine s "turn-ended"))))
        (check (contains? (format "~s" (bodies engine s "work-ended")) "all is well")))))

  (test "a login by a page, renewed when it is refused, and ended"
    (define (last-key) (get (car (reverse (login-log))) "key"))
    (with-examples '() (lambda () (load-example! "login.ss"))
      (lambda (engine s script work)
        (define (ask! text) (send! engine s text 'follow-up #f '((provider . "example") (model . "gpt-5.6-sol"))) (wait engine s))
        (define (failure) (get (last-body engine s "turn-ended") "message"))
        (ask! "a")
        (check (contains? (failure) "Nobody is signed in: chai sign-in example"))
        (let ([a (begin! engine "example")])
          (check-equal? '(200 "Chai has what it needs. You can close this page.\n") (browse (get (told-to-user a) "address")))
          (check-equal? '(("account" . "main")) (how-ended a)))
        (ask! "b")
        (check-equal? "hello" (last-reply engine s))
        (check-equal? 272000 (get (last-body engine s "model-started") "window"))
        (let ([before (last-key)])
          (browse (string-append (login-address) "/expire"))
          (ask! "c")
          (check-equal? 2 (count-of "message" engine s))
          (check (not (equal? before (last-key)))))
        ;; Two sessions that find the key refused at once renew it once: the
        ;; server ends a login of which one refresh token comes twice.
        (let ([other (create-session! engine work)] [renewals (lambda () (length (filter (lambda (e) (get e "given")) (login-log))))])
          (define before (renewals))
          (browse (string-append (login-address) "/expire"))
          (for-each (lambda (s) (send! engine s "e" 'follow-up #f '((provider . "example") (model . "gpt-5.6-sol")))) (list s other))
          (for-each (lambda (s) (wait engine s) (check-equal? "done" (get (last-body engine s "turn-ended") "reason"))) (list s other))
          (check-equal? (+ before 1) (renewals)))
        ;; The new key is not used where the login that goes with it cannot be
        ;; kept, or it would be lost once Chai ends.
        (let ([blocked (at "data/secrets/example.new")])
          (ensure-folder! blocked)
          (browse (string-append (login-address) "/expire"))
          (ask! "f")
          (check (contains? (failure) "another program writes there"))
          (check (get (car (reverse (login-log))) "given"))
          (delete-directory blocked))
        (browse (string-append (login-address) "/expire?all=1"))
        (ask! "d")
        (check (contains? (failure) "The login has ended. Sign in again: chai sign-in example")))))

  (test "a login with a server that gives no other refresh token, and does not say how long one lasts"
    (with-examples '() (lambda () (load-example! "login.ss"))
      (lambda (engine s script work)
        (define (ask! text)
          (send! engine s text 'follow-up #f '((provider . "example") (model . "gpt-5.6-sol")))
          (wait engine s)
          (get (last-body engine s "turn-ended") "reason"))
        (define (tell-login! . words) (browse (apply string-append (login-address) words)))
        (tell-login! "/keep")
        (let ([a (begin! engine "example")])
          (browse (get (told-to-user a) "address"))
          (check-equal? '(("account" . "main")) (how-ended a)))
        (check-equal? "done" (ask! "a"))
        (for-each
          (lambda (text)
            (tell-login! "/expire")
            (check-equal? "done" (ask! text)))
          '("b" "c"))
        ;; What goes wrong with one renewal is over with the next, and the login
        ;; is sent nowhere else.
        (for-each
          (lambda (trouble)
            (tell-login! "/expire")
            (tell-login! "/next?answers=" trouble)
            (check-equal? (list trouble "failed") (list trouble (ask! trouble)))
            (check-equal? (list trouble "done") (list trouble (ask! "again"))))
          '("hang" "502" "307"))
        (check (not (exists (lambda (e) (equal? (get e "path") "/elsewhere")) (login-log))))
        (tell-login! "/keep?off=1"))))

  (test "a login by a code that the user types at the vendor's page, whatever the server says until then"
    (with-examples '() (lambda () (load-example! "device.ss"))
      (lambda (engine s script work)
        (define (tell-login! . words) (browse (apply string-append (login-address) words)))
        (define (at-the-page what a) (tell-login! "/" what "?code=" (get (told-to-user a) "code")))
        (define (asked) (filter (lambda (e) (equal? (get e "refused") "authorization_pending")) (login-log)))
        (let ([before (length (login-log))])
          (tell-login! "/next?answers=502,slow_down")
          (let ([a (begin! engine "device" "work")])
            (check-equal? "https://login.example.com/device" (get (told-to-user a) "address"))
            (check-equal? "This sign-in wants nothing back." (give! a "x"))
            (eventually "it asks after the trouble" (lambda () (= 2 (length (asked)))))
            (at-the-page "approve" a)
            (check-equal? '(("account" . "work")) (how-ended a)))
          ;; Both have it wait longer, and it does not forget that.
          (let* ([times (map (lambda (e) (get e "at")) (list-tail (login-log) before))]
                 [waits (map - (cdr times) (list-head times (- (length times) 1)))])
            (check (> (car waits) 0.5))
            (check (for-all (lambda (wait) (> wait 1.0)) (cdr waits)))))
        (let ([both (map (lambda (name) (begin! engine "device" name)) '("home" "other"))])
          (for-each (lambda (a) (at-the-page "approve" a)) both)
          (for-each how-ended both)
          (check-equal? '#((("name" . "home")) (("name" . "other")) (("name" . "work")))
            (list->vector
              (sort (lambda (a b) (string<? (get a "name") (get b "name")))
                (vector->list (get (car (accounts-status engine (engine-registry engine))) "accounts"))))))
        (let ([a (begin! engine "device" "no")])
          (at-the-page "deny" a)
          (check-equal? '(("problem" . "It was refused at the vendor's page")) (how-ended a)))
        (let ([before (get (car (accounts-status engine (engine-registry engine))) "accounts")])
          (sign-out! engine (engine-registry engine) "device" "home")
          (check-equal? (- (vector-length before) 1) (vector-length (get (car (accounts-status engine (engine-registry engine))) "accounts")))))))

  (test "libraries of a plugin, imported by it and by one listed after it, in init.ss with the rest"
    (with-examples '(("go" ((call "shout" ("text" . "hi")) (call "weather" ("place" . "Rome"))) "end"))
      (lambda ()
        (load-own! "files" "search")
        (parameterize ([source-directories (list folder)]) (load-code "init.ss")))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("HI!" "sunny in Rome\n") (sort string<? (answers engine s)))
        (check (member "BE KIND!" (sections-of (last-body engine s "context-opened"))))
        (check (not (member "grep" (map tool-name (request-tools (car (script-requests script))))))))))

  (test "a library named by a manifest"
    (with-examples '(("go" ((call "yell" ("text" . "hi"))) "end")) (lambda () (load-example! "shouting/plugin.ss"))
      (lambda (engine s script work)
        (say engine s "go")
        (check-equal? '("HI!!!") (answers engine s)))))

  (test "the list of the interface has every name that a plugin sees"
    (define text (call-with-input-file "docs/plugin-interface.md" get-string-all))
    (define (name-char? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\! #\?))))
    (define words
      (let loop ([chars (string->list text)] [word '()] [found '()])
        (cond
          [(null? chars) found]
          [(name-char? (car chars)) (loop (cdr chars) (cons (car chars) word) found)]
          [else (loop (cdr chars) '() (cons (list->string (reverse word)) found))])))
    (check-equal? '() (remp (lambda (name) (member (symbol->string name) words)) (library-exports '(chai plugin))))))

(dynamic-wind write-examples! run-docs (lambda () (remove-tree! folder)))
