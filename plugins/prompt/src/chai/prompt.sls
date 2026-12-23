(library (chai prompt)
  (export identity surroundings)
  (import (chezscheme) (chai plugin))

  ;; An agent's text can stand in the place of this, and of nothing else that
  ;; the model is told.
  (define (identity session)
    (and (not (equal? (json-ref (session-agent session) "prompt") "replace"))
         "You are an agent that works for a user on their computer, with the tools you are given. Do what is asked and nothing more. Read a file before you change it. Say plainly what you did and what did not work."))

  (define (surroundings session)
    (let ([now (current-date)])
      (format
        "The session's folder is ~a, and relative paths start there. When the session began it was ~4,'0d-~2,'0d-~2,'0d. The system is ~a.~a"
        (session-folder session) (date-year now) (date-month now) (date-day now)
        (if (memq (machine-type) '(ta6osx tarm64osx)) "macOS" "Linux")
        (let ([folders (session-setting session 'folders)])
          (if (and folders (> (vector-length folders) 0))
              (format " These folders belong to the work too: ~{~a~^, ~}." (vector->list folders))
              ""))))))
