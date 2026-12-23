(library (chai context-files)
  (export add-context-files! joined told?)
  (import (chezscheme) (chai plugin) (chai front-matter) (chai paths))

  (define (joined texts)
    (and (pair? texts)
         (fold-left (lambda (whole text) (string-append whole "\n\n" text)) (car texts) (cdr texts))))

  ;; Whether the session's agent is to be told of TEXT. Without the FIELD it
  ;; is told of all.
  (define (told? session field text)
    (let ([patterns (json-ref (session-agent session) field)])
      (or (not patterns) (exists (lambda (pattern) (matches? pattern text)) (names-in patterns)))))

  (define (context-files settings-folder)
    (lambda (session)
      (joined
        (map (lambda (path) (format "Instructions from ~a:\n\n~a" path (file-text path)))
             (filter (lambda (path) (and (file-exists? path) (told? session "context-files" path)))
               (map (lambda (folder) (in-folder folder "AGENTS.md"))
                    (cons settings-folder (folders-to (session-folder session)))))))))
  (define (add-context-files! settings-folder)
    (register-setting! 'context-files '(agent) names?)
    (register-prompt-section! "context-files" (context-files settings-folder))))
