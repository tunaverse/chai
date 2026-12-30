#!chai
(plugin context-files)
(import (chai) (sessions) (sessions places) (models) (options))

(options:define-option files '() (lambda (v) (and (list? v) (for-all string? v)))
  "Instruction files beside ~/.config/chai/AGENTS.md and the folders'. A relative one is looked for in ~/.config/chai.")

;; The folder and all that it is in, the outermost first.
(define (%folders folder)
  (let loop ([folder folder] [found '()])
    (let ([parent (path-parent folder)])
      (if (or (string=? parent folder) (string=? parent ""))
          (cons folder found)
          (loop parent (cons folder found))))))

(define (%file folder)
  (exists (lambda (name)
            (let ([path (string-append (if (string=? folder "/") "" folder) "/" name)])
              (and (file-exists? path) (not (file-directory? path)) path)))
    '("AGENTS.md" "CLAUDE.md")))

;; Read for each request, so that the model is told of a change.
(define (%told path)
  (let ([text (call-with-input-file path get-string-all)])
    (format "Instructions from ~a:\n\n~a" path (if (eof-object? text) "" text))))

(define (%of-folders folders)
  (fold-right
    (lambda (folder found)
      (let ([path (%file folder)])
        (if path
            (guard (c [(i/o-error? c) (report c) found]) (cons (%told path) found))
            found)))
    '()
    folders))

(define %complained (make-hashtable string-hash string=?))
(define %mutex (make-mutex))
;; Once each: the files are read for every request.
(define (%complain! text)
  (when (with-mutex %mutex
          (and (not (hashtable-contains? %complained text))
               (begin (hashtable-set! %complained text #t) #t)))
    (report-warning 'context-files "~a" text)))

(define (%named)
  (fold-right
    (lambda (name found)
      (let ([path (full-path name (config-folder))])
        (guard (c [(i/o-error? c) (%complain! (format "~a cannot be read" path)) found])
          (if (file-exists? path)
              (cons (%told path) found)
              (begin (%complain! (format "there is no ~a" path)) found)))))
    '()
    (remp (lambda (name) (string=? name "")) (files))))

(advice-add! models:system
  (lambda (next s)
    ;; The user's own come before the folders'.
    (append (next s)
      (%of-folders (list (config-folder)))
      (%named)
      (%of-folders (%folders (sessions:about s "folder"))))))
