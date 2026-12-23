;;; Plugins that are Git repositories.
(import (chezscheme) (test) (support) (scripted) (chai engine) (chai plugin) (chai engine fetched)
  (only (chai engine system) path-join ensure-folder!) (only (chai engine errors) condition-text))

(define (sh folder . lines)
  (for-each
    (lambda (line)
      (let ([status
             (system
               (format "cd '~a' && env GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 GIT_AUTHOR_NAME=a GIT_AUTHOR_EMAIL=a@b GIT_COMMITTER_NAME=a GIT_COMMITTER_EMAIL=a@b sh -c '~a' > /dev/null 2>&1"
                 folder line))])
        (unless (eqv? status 0) (error 'sh "failed" line))))
    lines))
(define (write! path text) (call-with-output-file path (lambda (out) (display text out)) 'truncate))
(define (head repository)
  (sh repository "git rev-parse HEAD > ../head")
  (call-with-input-file (path-join (path-parent repository) "head") get-line))

;; A plugin whose tool says TEXT, and that has it from a file of its own.
(define (commit! repository text)
  (write! (path-join repository "words.ss") (format "(define words ~s)" text))
  (write! (path-join repository "plugin.ss")
    "(include \"words.ss\") (register-tool! (make-agent-tool \"says\" \"\" '() (lambda (call) (done words))))")
  (sh repository "git add -A" "git commit -q -m x"))

(define-syntax with-repository
  (syntax-rules ()
    [(_ (folder repository url) body ...)
     (let* ([folder (new-folder)] [repository (path-join folder "says")] [url (string-append "file://" repository)])
       (ensure-folder! repository)
       (sh repository "git init -q -b main")
       (commit! repository "one")
       (dynamic-wind void (lambda () body ...) (lambda () (remove-folder folder))))]))

;; What the plugin's tool says in an engine that loads it with USE!, or why it
;; did not load.
(define (said folder use!)
  (let ([script (make-script '(("go" ((call "says")) "end")))])
    (call-with-engine folder (scripted-plugins script use!)
      (lambda (engine)
        (let ([s (create-session! engine folder)])
          (say engine s "go")
          (let ([failed (get (session-state engine s) "failed-plugins")])
            (if failed (get (vector-ref failed 0) "problem") (caddr (car (results engine s))))))))))

(test "a plugin is fetched once, and follows its main branch only when it is updated"
  (with-repository (folder repository url)
    (define (use!) (use-plugin url))
    (define first (head repository))
    (check-equal? '() (update-plugins! (path-join folder "data")))
    (check-equal? "one" (said folder use!))
    (commit! repository "two")
    (check-equal? "one" (said folder use!))
    (check-equal? (list (list url first (head repository))) (update-plugins! (path-join folder "data")))
    (check-equal? "two" (said folder use!))
    (check-equal? (list (list url (head repository) (head repository))) (update-plugins! (path-join folder "data")))
    ;; Without the address, what was fetched still loads, and an update says so.
    (rename-file repository (string-append repository "-gone"))
    (check-equal? "two" (said folder use!))
    (check (contains? (condition-text (caddr (car (update-plugins! (path-join folder "data"))))) url))))

(test "a plugin follows its main branch when that gets another name"
  (with-repository (folder repository url)
    (define (use!) (use-plugin url))
    (check-equal? "one" (said folder use!))
    (sh repository "git branch -m main trunk")
    (commit! repository "two")
    (check-equal? (head repository) (caddr (car (update-plugins! (path-join folder "data")))))
    (check-equal? "two" (said folder use!))))

(test "a plugin at a commit stays there, and is fetched when that is new"
  (with-repository (folder repository url)
    (define first (head repository))
    (commit! repository "two")
    (check-equal? "one" (said folder (lambda () (use-plugin url [commit first]))))
    (commit! repository "three")
    (let ([third (head repository)])
      (commit! repository "four")
      (check-equal? "three" (said folder (lambda () (use-plugin url [commit third])))))
    (check-equal? "one" (said folder (lambda () (use-plugin url [commit (substring first 0 8)]))))))

(test "what cannot be fetched or is no plugin says why"
  (with-repository (folder repository url)
    (sh repository "git rm -q plugin.ss" "git commit -q -m x")
    (for-each
      (lambda (use! why) (check (contains? (said folder use!) why)))
      (list (lambda () (use-plugin url)) (lambda () (use-plugin url [commit "0123456789"])) (lambda () (use-plugin "file:///none/x"))
        (lambda () (use-plugin url [commit "--x"])))
      (list "has no file plugin.ss" "has no commit 0123456789" "file:///none/x: fatal" "is not a commit"))))
