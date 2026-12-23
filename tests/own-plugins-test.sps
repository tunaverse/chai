(import (chezscheme) (test) (support) (scripted) (chai engine) (chai plugin)
  (only (chai engine system) path-join ensure-folder! remove-tree! random-id)
  (only (chai engine core) engine-registry) (only (chai engine registry) registered-plugins plugin-name plugin-state))

(define (forms path)
  (call-with-input-file path
    (lambda (in)
      (let loop ([found '()])
        (let ([form (read in)])
          (if (eof-object? form) (reverse found) (loop (cons form found))))))))

(define (files folder extension)
  (apply append
    (map (lambda (name)
           (let ([path (string-append folder "/" name)])
             (cond
               [(file-directory? path) (files path extension)]
               [(string=? (path-extension path) extension) (list path)]
               [else '()])))
         (sort string<? (directory-list folder)))))

;; (name . required?) of each that the program loads, in its order.
(define listed
  (let find ([form (forms "program/chai/main.sls")])
    (cond
      [(not (pair? form)) '()]
      [(and (eq? (car form) 'plugin) (pair? (cdr form)) (string? (cadr form)))
       (list (cons (cadr form) (and (pair? (cddr form)) (equal? (caddr form) '[required]))))]
      [else (append (find (car form)) (find (cdr form)))])))
(define names (map car listed))

(define (sources name) (let ([folder (format "plugins/~a/src" name)]) (if (file-directory? folder) (files folder "sls") '())))
(define (libraries-of name) (map (lambda (path) (cadr (car (forms path)))) (sources name)))

(define (library-of spec)
  (if (memq (car spec) '(only except prefix rename for)) (library-of (cadr spec)) spec))
;; Every library that an import or an environment anywhere in FORM names.
(define (imported form)
  (cond
    [(and (pair? form) (list? form))
     (case (car form)
       [(import) (map library-of (cdr form))]
       ;; Chez's procedure, and not an option of that name.
       [(environment)
        (if (for-all (lambda (a) (and (pair? a) (eq? (car a) 'quote))) (cdr form))
            (map (lambda (a) (library-of (cadr a))) (cdr form))
            (apply append (map imported form)))]
       [else (apply append (map imported form))])]
    [(pair? form) (append (imported (car form)) (imported (cdr form)))]
    [else '()]))

;; What every plugin can import.
(define open-to-all
  '((chezscheme) (ai) (json) (process) (host) (digest) (net) (net unix) (libcurl) (sqlite) (chai plugin) (chai places)))

(define (check-imports)
  (test "a plugin of Chai imports what any could, and libraries of those listed before it"
    (check-equal? (sort string<? names) (sort string<? (directory-list "plugins")))
    (let loop ([left names] [before '()])
      (unless (null? left)
        (let* ([name (car left)] [allowed (append open-to-all before (libraries-of name))])
          (for-each
            (lambda (path)
              (for-each
                (lambda (library)
                  (unless (member library allowed)
                    (check-equal? (list path "imports only what it may") (list path library))))
                (imported (forms path))))
            (cons (format "plugins/~a/plugin.ss" name) (sources name)))
          (loop (cdr left) (append before (libraries-of name))))))))

(define (check-loading)
  (test "each loads as another plugin would, by its plugin.ss"
    ;; Outside every project, as this one could be in some.
    (let ([folder (path-join "/var/tmp" (string-append "chai-test-" (random-id)))])
      (dynamic-wind
        (lambda ()
          (ensure-folder! (path-join folder "work"))
          (putenv "HOME" (path-join folder "home"))
          (putenv "XDG_CONFIG_HOME" (path-join folder "home/.config"))
          (for-each
            (lambda (name)
              (ensure-folder! (path-join folder name))
              (call-with-output-file (path-join folder name "plugin.ss")
                (lambda (out) (display (call-with-input-file (format "plugins/~a/plugin.ss" name) get-string-all) out))))
            names))
        (lambda ()
          (define script (make-script '(("go" ((call "write" ("path" . "made") ("content" . "x")) (call "read" ("path" . "none")) (call "bash" ("command" . "echo a"))) "end"))))
          (define engine
            (open-engine (path-join folder "data")
              (lambda ()
                (register-provider! "scripted" (script-provider script))
                (set-default-settings! '((provider . "scripted") (model . "m1")))
                (for-each
                  (lambda (entry)
                    (if (cdr entry)
                        (load-plugin (path-join folder (car entry) "plugin.ss") [required])
                        (load-plugin (path-join folder (car entry) "plugin.ss"))))
                  listed))))
          (let ([s (create-session! engine (path-join folder "work") '((mode . "allow")))])
            (check-equal? (map (lambda (name) (list name 'on)) names)
              (map (lambda (p) (list (plugin-name p) (plugin-state p))) (registered-plugins (engine-registry engine))))
            (say engine s "go")
            (check-equal? '("bash done" "read failed" "write done")
              (sort string<? (map (lambda (r) (string-append (car r) " " (cadr r))) (results engine s))))
            (check (exists (lambda (text) (contains? text "The session's folder is"))
                     (sections-of (last-body engine s "context-opened")))))
          (close-engine engine 0))
        (lambda () (remove-tree! folder))))))

(check-imports)
(check-loading)
