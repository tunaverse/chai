(import (chezscheme) (test) (support) (scripted) (chai engine) (only (chai engine system) path-join ensure-folder!) (chai tools search))

(define (put! folder name text)
  (let ([path (path-join folder name)])
    (ensure-folder! (path-parent path))
    (call-with-output-file path (lambda (out) (display text out)) 'truncate)))

;; Each STEP is a list of calls; gives the results, each (NAME OUTCOME TEXT).
(define (results-of folder . calls)
  (let ([script (make-script (list (cons "go" (append (map list calls) '("end")))))])
    (call-with-engine folder
      (scripted-plugins script (lambda () (for-each register-tool! (list grep-tool find-tool ls-tool))))
      (lambda (engine)
        (let ([s (create-session! engine (work-folder-of folder))])
          (say engine s "go")
          (results engine s))))))
(define (texts results) (map caddr results))

(define-syntax with-files
  (syntax-rules ()
    [(_ (folder work) ([name text] ...) body ...)
     (let* ([folder (new-folder)] [work (work-folder-of folder)])
       (dynamic-wind void
         (lambda () (put! work name text) ... (let () body ...))
         (lambda () (remove-folder folder))))]))

(test "grep gives lines with their files and numbers, and leaves out what git is told to ignore"
  (with-files (folder work)
    ([".gitignore" "built\n"] ["a.ss" "one\nfoo(1)\n"] ["sub/b.ts" "FOO\nfoo\n"] ["built/c" "foo\n"] ["sub/.git/HEAD" "foo\n"] ["bin" "foo\x0;\n"])
    (check-equal?
      (list "a.ss:2:foo(1)\nsub/b.ts:2:foo\n" "a.ss:2:foo(1)\n" "sub/b.ts:1:FOO\nsub/b.ts:2:foo\n" "b.ts:1:FOO\nb.ts:2:foo\n" "sub/b.ts:2:foo\n"
        "Nothing matches." "b.ts-1-FOO\nb.ts:2:foo\n" "a.ss:2:foo(1)\n[There are more than 1 lines. Ask for less, or give a larger limit.]")
      (texts
        (results-of folder '(call "grep" ("pattern" . "fo+")) '(call "grep" ("pattern" . "foo(1)") ("literal" . #t))
          '(call "grep" ("pattern" . "foo") ("glob" . "*.ts") ("ignore-case" . #t)) '(call "grep" ("pattern" . "^foo|FOO$") ("path" . "sub"))
          '(call "grep" ("pattern" . "foo") ("glob" . "sub/**/*.ts")) '(call "grep" ("pattern" . "none"))
          '(call "grep" ("pattern" . "foo") ("path" . "sub/b.ts") ("context" . 1)) '(call "grep" ("pattern" . "foo") ("limit" . 1)))))
    (let ([results (results-of folder '(call "grep" ("pattern" . "(")) '(call "grep" ("pattern" . "x") ("path" . "none")))])
      (check-equal? '("failed" "failed") (map cadr results))
      (check (contains? (caddr (car results)) "regular expression")))))

(define (finds pattern . more) `(call "find" ("pattern" . ,pattern) ,@more))

(test "find goes by a file's name, or by its path, in a repository, in those inside it, and outside"
  (with-files (folder work)
    ([".gitignore" "built\n"] ["a.ss" ""] ["sub/b.ss" ""] ["built/c.ss" ""] ["é/d.ss" ""])
    (define calls (list (finds "*.ss") (finds "sub/*") (finds "*.ss" '("path" . "sub")) (finds "none") (finds "*.ss" '("limit" . 1))))
    (define found (list "a.ss\nsub/b.ss\né/d.ss\n" "sub/b.ss\n" "b.ss\n" "Nothing matches."
                    "a.ss\n[There are more than 1 files. Ask for less, or give a larger limit.]"))
    (system (format "git init -q '~a'; git init -q '~a/sub'" work work))
    (check-equal? found (texts (apply results-of folder calls)))
    (system (format "rm -rf '~a/.git'" work))
    (check-equal? (cons "a.ss\nbuilt/c.ss\nsub/b.ss\né/d.ss\n" (cdr found)) (texts (apply results-of folder calls)))))

(test "ls names what is in a folder"
  (with-files (folder work) ([".hidden" ""] ["a" ""] ["sub/b" ""])
    (check-equal? '(".hidden\na\nsub/\n" "b\n" "a.")
      (map (lambda (t) (if (contains? t "not a folder") "a." t))
        (texts (results-of folder '(call "ls") '(call "ls" ("path" . "sub")) '(call "ls" ("path" . "a"))))))))
