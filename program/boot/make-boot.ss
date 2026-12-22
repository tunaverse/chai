;;; make-boot.ss CHEZ-FOLDER OBJECTS OUTPUT SHARED-OBJECT ...
(define chez-folder (car (command-line-arguments)))
(define objects (cadr (command-line-arguments)))
(define output (caddr (command-line-arguments)))
(define shared-objects (cdddr (command-line-arguments)))

;; The libraries find C's functions in the program itself. Here it is Chez,
;; which has them once what holds them is loaded for all to see.
(define c-dlopen
  (begin
    (load-shared-object #f)
    (foreign-procedure "dlopen" (string int) uptr)))
(define now-and-global (if (memq (machine-type) '(ta6osx tarm64osx)) #x0A #x102))
(for-each
  (lambda (path)
    (when (= (c-dlopen path now-and-global) 0) (errorf 'make-boot "cannot load ~a" path)))
  shared-objects)

(compile-file-message #f)
(define start (string-append objects "/scheme-start.so"))
(compile-file "program/boot/scheme-start.ss" start)

;; library-requirements gives only what a library needs directly, so they are
;; walked depth first: each lands after everything it needs. Chez's own have
;; no object file.
(define ordered
  (let loop ([todo '((chez-agent main))] [done '()])
    (cond
      [(null? todo) done]
      [(member (car todo) done) (loop (cdr todo) done)]
      [else
       (let ([lib (car todo)])
         (environment lib)
         (invoke-library lib)
         (let ([done (loop (library-requirements lib) done)])
           (loop (cdr todo) (if (library-object-filename lib) (append done (list lib)) done))))])))

(define (in-output name) (string-append output "/" name))

;; Chez 10.4.1 empties every fxvector literal that vfasl-convert-file writes,
;; and (json) has two tables of them, so only Chez's own boot files are
;; converted, which starts them sooner.
(apply make-boot-file (in-output "agent.boot") '("scheme" "petite")
  (append (map library-object-filename ordered) (list start)))
(vfasl-convert-file (string-append chez-folder "/petite.boot") (in-output "petite.boot") '())
(vfasl-convert-file (string-append chez-folder "/scheme.boot") (in-output "scheme.boot") '("petite"))
