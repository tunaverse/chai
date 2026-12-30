#!chai
(plugin context-files)
(import (chai) (sessions) (sessions places) (models))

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
(define (%instructions folder)
  (fold-right
    (lambda (folder found)
      (let ([path (%file folder)])
        (if path
            (guard (c [(i/o-error? c) (report c) found])
              (let ([text (call-with-input-file path get-string-all)])
                (cons (format "Instructions from ~a:\n\n~a" path (if (eof-object? text) "" text)) found)))
            found)))
    '()
    (cons (config-folder) (%folders folder))))

(advice-add! models:system
  (lambda (next s) (append (next s) (%instructions (sessions:about s "folder")))))
