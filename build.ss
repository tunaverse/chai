(unless (and (threaded?)
             (let-values ([(major minor patch) (scheme-version-number)])
               (or (> major 10) (and (= major 10) (or (> minor 4) (and (= minor 4) (>= patch 1)))))))
  (errorf 'build "need threaded Chez Scheme 10.4.1 or later, not ~a (~a)"
    (scheme-version) (if (threaded?) "threaded" "non-threaded")))

(define level (string->number (car (command-line-arguments))))
(define object-root (cadr (command-line-arguments)))
;; The program's build has its dependencies compiled otherwise, and no tests.
(define tests? (null? (cddr (command-line-arguments))))

(define plugin-roots
  (map (lambda (name) (string-append "plugins/" name "/src"))
       (filter (lambda (name) (file-directory? (string-append "plugins/" name "/src")))
         (sort string<? (directory-list "plugins")))))

(define library-roots
  (map (lambda (root) (cons root (string-append object-root "/" root)))
       (append '("src" "program") plugin-roots (if tests? '("tests/lib") '()))))

(library-directories (append library-roots (library-directories)))
(source-directories (cons "." (source-directories)))
(compile-imported-libraries #t)
(optimize-level level)
;; Keeps the frame of a failing call, so a backtrace or a test failure
;; points at the faulting expression.
(debug-level 2)
(generate-inspector-information #t)
(compile-file-message #f)

(define compiled 0)
(define problems 0)

(define (report c)
  (set! problems (+ problems 1))
  (display-condition c (console-error-port))
  (newline (console-error-port)))

;; Compiling a library compiles its body twice, once to install it and once
;; for the object file, so one warning can be raised twice; report each
;; distinct message once.
(define seen-warnings (make-hashtable string-hash string=?))

;; An object compiled with a warning is still written; deleting it makes the
;; next build compile it again and fail again until the source is fixed.
(define (compiling src obj compile)
  (set! compiled (+ compiled 1))
  (printf "compiling ~a\n" src)
  (let ([problems-before problems] [finished? #f])
    (dynamic-wind
      void
      (lambda () (compile src obj) (set! finished? #t))
      (lambda ()
        (unless (and finished? (= problems problems-before))
          (when (file-exists? obj) (delete-file obj)))))))

(compile-library-handler (lambda (src obj) (compiling src obj compile-library)))
(compile-program-handler (lambda (src obj) (compiling src obj compile-program)))

;; Chez reports wrong argument counts only as warnings, so warnings fail
;; the build. A guard would stop the compile at the first warning; returning
;; from the handler lets it continue and report every warning.
(define (with-warnings-as-errors thunk)
  (guard (c [#t (report c)])
    (with-exception-handler
      (lambda (c)
        (if (warning? c)
            (let ([text (call-with-string-output-port
                          (lambda (p) (display-condition c p)))])
              (unless (hashtable-ref seen-warnings text #f)
                (hashtable-set! seen-warnings text #t)
                (report c)))
            (raise-continuable c)))
      thunk)))

(define (ensure-parent-directory file)
  (let loop ([d (path-parent file)])
    (unless (or (string=? d "") (file-directory? d))
      (loop (path-parent d))
      (mkdir d))))

(define (find-files dir extension)
  (if (file-directory? dir)
      (let walk ([dir dir])
        (apply append
          (map (lambda (f)
                 (let ([p (string-append dir "/" f)])
                   (cond
                     [(file-directory? p) (walk p)]
                     [(equal? (path-extension p) extension) (list p)]
                     [else '()])))
               (sort string<? (directory-list dir)))))
      '()))

(define (build-each maybe-compile sources object-file)
  (for-each
    (lambda (src)
      (let ([obj (object-file src)])
        (ensure-parent-directory obj)
        (with-warnings-as-errors (lambda () (maybe-compile src obj)))))
    sources))

(for-each
  (lambda (root)
    (build-each maybe-compile-library (find-files (car root) "sls")
      (lambda (src)
        (string-append (cdr root)
          (substring (path-root src) (string-length (car root)) (string-length (path-root src)))
          ".so"))))
  library-roots)

(when tests?
  (build-each maybe-compile-program (find-files "tests" "sps")
    (lambda (src) (string-append object-root "/" (path-root src) ".so"))))

(printf "build: ~a compiled, ~a problems\n" compiled problems)
(exit (if (= problems 0) 0 1))
