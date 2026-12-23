;;; Plugins that are folders or Git repositories, the libraries that they
;;; bring, and updates.
(import (chezscheme) (test) (support) (scripted) (chai engine) (chai plugin) (chai manager)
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

;; Stands for the process of its own in which the program tries a commit: an
;; engine over an empty folder that loads what USE! does with URL at COMMIT.
(define (try-with folder use!)
  (lambda (url commit)
    (let ([tried (path-join folder "trial")])
      (parameterize ([plugin-store (path-join folder "data")] [plugin-trial (cons url commit)])
        (let ([failed
               (call-with-engine tried (scripted-plugins (make-script '()) use!)
                 (lambda (engine)
                   (let* ([s (create-session! engine tried)] [left (get (session-state engine s) "failed-plugins")])
                     (map (lambda (p) (cons (get p "name") (get p "problem"))) (vector->list (or left '#()))))))])
          ;; A plugin of others has its address in the program's answer.
          (map (lambda (f) (cons (if (string=? (car f) "says") url (car f)) (cdr f))) failed))))))
(define (update folder use!) (update-plugins! (path-join folder "data") (try-with folder use!)))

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
    (check-equal? '() (update folder use!))
    (check-equal? "one" (said folder use!))
    (commit! repository "two")
    (check-equal? "one" (said folder use!))
    (check-equal? (list (list url first (head repository) #f)) (update folder use!))
    (check-equal? "two" (said folder use!))
    (check-equal? (list (list url (head repository) (head repository) #f)) (update folder use!))
    ;; Without the address, what was fetched still loads, and an update says so.
    (rename-file repository (string-append repository "-gone"))
    (check-equal? "two" (said folder use!))
    (check (contains? (cadddr (car (update folder use!))) url))))

(test "an update that does not load leaves the old commit in use"
  (with-repository (folder repository url)
    (define (use!) (use-plugin url))
    (define first (head repository))
    (check-equal? "one" (said folder use!))
    (write! (path-join repository "plugin.ss") "(car 1)")
    (sh repository "git commit -q -a -m broken")
    (let ([result (car (update folder use!))])
      (check-equal? (list url first first) (list-head result 3))
      (check (contains? (cadddr result) "did not load, and the old one is kept: car: 1 is not a pair")))
    (check-equal? "one" (said folder use!))
    (commit! repository "three")
    (check-equal? (list (list url first (head repository) #f)) (update folder use!))
    (check-equal? "three" (said folder use!))))

(test "an update that another plugin cannot live with leaves the old commit in use"
  (with-repository (folder repository url)
    (define (use!)
      (use-plugin url)
      (load-plugin (path-join folder "needs.ss")))
    (define first (head repository))
    ;; It takes the name that the newest of the other will want.
    (write! (path-join folder "needs.ss") "(register-tool! (make-agent-tool \"mine\" \"\" '() (lambda (call) (done \"\"))))")
    (check-equal? "one" (said folder use!))
    (write! (path-join repository "plugin.ss") "(register-tool! (make-agent-tool \"mine\" \"\" '() (lambda (call) (done \"\"))))")
    (sh repository "git commit -q -a -m takes")
    (let ([result (car (update folder use!))])
      (check-equal? (list url first first) (list-head result 3))
      (check (contains? (cadddr result) "needs would not load: register-tool!: there is already a tool named \"mine\"")))))

(test "a plugin follows its main branch when that gets another name"
  (with-repository (folder repository url)
    (define (use!) (use-plugin url))
    (check-equal? "one" (said folder use!))
    (sh repository "git branch -m main trunk")
    (commit! repository "two")
    (check-equal? (head repository) (caddr (car (update folder use!))))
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

;;; Libraries. Chez keeps what it has loaded, so each test has names of its own.

;; A library NAME whose procedure says WORDS.
(define (library! folder name export words)
  (ensure-folder! folder)
  (write! (path-join folder (format "~a.sls" name))
    (format "(library (~a) (export ~a) (import (chezscheme)) (define (~a) ~s))" name export export words)))
;; A plugin in FOLDER/NAME whose tool is NAME and says what BODY gives.
(define (plugin! folder name imports body)
  (ensure-folder! (path-join folder name))
  (write! (path-join folder name "plugin.ss")
    (format "~a (register-tool! (make-agent-tool ~s \"\" '() (lambda (call) (done ~a))))" imports name body)))

;; What the tools of the plugins that USE! loads say, and the names and
;; problems of those that did not load.
(define (loaded folder use! . names)
  (let ([script (make-script `(("go" ,(map (lambda (name) `(call ,name)) names) "end")))])
    (call-with-engine folder (scripted-plugins script use!)
      (lambda (engine)
        (let ([s (create-session! engine folder)])
          (say engine s "go")
          (cons (map caddr (results engine s))
            (map (lambda (p) (list (get p "name") (get p "problem")))
              (vector->list (or (get (session-state engine s) "failed-plugins") '#())))))))))

(define-syntax with-folder
  (syntax-rules ()
    [(_ folder body ...) (let ([folder (new-folder)]) (dynamic-wind void (lambda () body ...) (lambda () (remove-folder folder))))]))

(test "a plugin's src is importable by one listed after it, and its objects are kept in the store"
  (with-folder folder
    (library! (path-join folder "base" "src") "first-words" "first-words" "from base")
    (plugin! folder "base" "(import (first-words))" "(first-words)")
    (plugin! folder "user" "(import (first-words))" "(first-words)")
    (plugin! folder "early" "(import (first-words))" "(first-words)")
    (let ([found (loaded folder (lambda () (for-each (lambda (name) (load-plugin (path-join folder name "plugin.ss"))) '("early" "base" "user")))
                   "base" "user")])
      (check-equal? '("from base" "from base") (car found))
      (check-equal? "early" (caar (cdr found))))
    (check (exists (lambda (object) (file-exists? (path-join folder "data/compiled" object "first-words.so")))
             (directory-list (path-join folder "data/compiled"))))
    (check (not (file-exists? (path-join folder "base/src/first-words.so"))))))

(test "two libraries of one name, and one that Chai holds, are refused by name"
  (with-folder folder
    (library! (path-join folder "a" "src") "same-words" "same-words" "a")
    (library! (path-join folder "b" "src") "same-words" "same-words" "b")
    (ensure-folder! (path-join folder "c/src/chai"))
    (write! (path-join folder "c/src/chai/plugin.sls") "(library (chai plugin) (export) (import (chezscheme)))")
    (for-each (lambda (name) (plugin! folder name "" "\"\"")) '("a" "b" "c"))
    (let ([failed (cdr (loaded folder (lambda () (for-each (lambda (name) (load-plugin (path-join folder name "plugin.ss"))) '("a" "b" "c")))))])
      (check-equal? '("b" "c") (map car failed))
      (check (contains? (cadr (car failed)) "there is a library (same-words) in"))
      (check (contains? (cadr (cadr failed)) "there is a library (chai plugin) already")))))

(test "the libraries of a plugin that is turned off or fails go with it"
  (with-folder folder
    (library! (path-join folder "a" "src") "gone-words" "gone-words" "a")
    (plugin! folder "a" "" "\"\"")
    (plugin! folder "b" "(import (gone-words))" "(gone-words)")
    (let ([failed (cdr (loaded folder
                         (lambda ()
                           (load-plugin (path-join folder "a/plugin.ss"))
                           (without-plugin "a")
                           (load-plugin (path-join folder "b/plugin.ss")))))])
      (check-equal? '("b") (map car failed))
      (check (contains? (cadr (car failed)) "gone-words")))))

;; A repository with one library, committed.
(define (library-repository! folder name words)
  (define repository (path-join folder name))
  (library! (path-join repository "src") name name words)
  (unless (file-directory? (path-join repository ".git")) (sh repository "git init -q -b main"))
  (sh repository "git add -A" "git commit -q -m x")
  repository)
(define (manifest! folder plugin name commit . more)
  (write! (path-join folder plugin "chai.manifest")
    (format "(library ~a (git \"file://~a\") (commit ~s) (library-directories (\"src\" . \"build/obj/src\")) ~a)"
      name (path-join folder name) commit (if (pair? more) (car more) "(build)"))))

(test "a manifest's library is fetched at its commit, and the newer of two serves both plugins"
  (with-folder folder
    (define older (begin (library-repository! folder "shared-words" "one") (head (path-join folder "shared-words"))))
    (define newer (begin (library-repository! folder "shared-words" "two") (head (path-join folder "shared-words"))))
    (define (use! . names) (lambda () (for-each (lambda (name) (load-plugin (path-join folder name "plugin.ss"))) names)))
    (for-each (lambda (name) (plugin! folder name "(import (shared-words))" "(shared-words)")) '("new" "old"))
    (manifest! folder "new" "shared-words" newer)
    (manifest! folder "old" "shared-words" older)
    (check-equal? '(("two" "two")) (loaded folder (use! "new" "old") "new" "old"))))

(test "a plugin that needs a newer library than the one loaded, one from elsewhere or one with a C build is refused"
  (with-folder folder
    (define older (begin (library-repository! folder "held-words" "one") (head (path-join folder "held-words"))))
    (define newer (begin (library-repository! folder "held-words" "two") (head (path-join folder "held-words"))))
    (define (use! . names) (lambda () (for-each (lambda (name) (load-plugin (path-join folder name "plugin.ss"))) names)))
    (for-each (lambda (name) (plugin! folder name "(import (held-words))" "(held-words)")) '("old" "new"))
    (for-each (lambda (name) (plugin! folder name "" "\"\"")) '("else" "built"))
    (manifest! folder "old" "held-words" older)
    (manifest! folder "new" "held-words" newer)
    (manifest! folder "else" "held-words" older)
    (write! (path-join folder "else/chai.manifest") (format "(library held-words (git \"file:///elsewhere\") (commit ~s))" older))
    (manifest! folder "built" "c-words" older "(build \"make\")")
    (let* ([found (loaded folder (use! "old" "new" "else" "built") "old")] [failed (cdr found)])
      (check-equal? '("one") (car found))
      (check-equal? '("new" "else" "built") (map car failed))
      (check (contains? (cadr (car failed)) "List the plugin that needs that one first"))
      (check (contains? (cadr (cadr failed)) "file:///elsewhere"))
      (check (contains? (cadr (caddr failed)) "needs a C build, which Chai cannot do yet")))))
