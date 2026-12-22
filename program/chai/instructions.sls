(library (chai instructions)
  (export identity surroundings context-files skills-list read-skill)
  (import (chezscheme) (chai plugin) (chai front-matter) (chai paths))

  ;; An agent's text can stand in the place of this, and of nothing else that
  ;; the model is told.
  (define (identity session)
    (and (not (equal? (json-ref (session-agent session) "prompt") "replace"))
         "You are an agent that works for a user on their computer, with the tools you are given. Do what is asked and nothing more. Read a file before you change it. Say plainly what you did and what did not work."))

  (define (surroundings session)
    (let ([now (current-date)])
      (format
        "The session's folder is ~a, and relative paths start there. When the session began it was ~4,'0d-~2,'0d-~2,'0d. The system is ~a."
        (session-folder session) (date-year now) (date-month now) (date-day now)
        (if (memq (machine-type) '(ta6osx tarm64osx)) "macOS" "Linux"))))

  (define (joined texts)
    (and (pair? texts)
         (fold-left (lambda (whole text) (string-append whole "\n\n" text)) (car texts) (cdr texts))))

  ;; Whether the session's agent is to be told of TEXT. Without the FIELD it
  ;; is told of all.
  (define (told? session field text)
    (let ([patterns (json-ref (session-agent session) field)])
      (or (not patterns) (exists (lambda (pattern) (matches? pattern text)) (vector->list patterns)))))

  (define (context-files settings-folder)
    (lambda (session)
      (joined
        (map (lambda (path) (format "Instructions from ~a:\n\n~a" path (file-text path)))
             (filter (lambda (path) (and (file-exists? path) (told? session "context-files" path)))
               (map (lambda (folder) (in-folder folder "AGENTS.md"))
                    (cons settings-folder (folders-to (session-folder session)))))))))

  ;; (name . description), or #f for one that has no description, or that
  ;; only its user may begin.
  (define (read-skill path)
    (let-values ([(head body) (split-front-matter (file-text path))])
      (define fields (named-entries head void))
      (define (field name) (cond [(assoc name fields) => (lambda (f) (entry-text (cdr f)))] [else #f]))
      (define description (field "description"))
      (and description (not (string=? description "")) (not (equal? (field "disable-model-invocation") "true"))
           (cons (or (field "name") (path-last (path-parent path))) description))))

  (define (skills-in folder)
    (if (file-directory? folder)
        (filter file-exists?
          (map (lambda (name) (in-folder (in-folder folder name) "SKILL.md")) (sort string<? (directory-list folder))))
        '()))

  ;; FOLDERS are the user's own, and PROJECTS gives, for a session's folder,
  ;; those of projects there, the nearest first. Of two skills with one name,
  ;; the first counts.
  (define (skills-list folders projects)
    (lambda (session)
      (let loop ([paths
                  (apply append
                    (map skills-in
                      (append
                        (map (lambda (folder) (in-folder folder ".agents/skills")) (projects (session-folder session)))
                        folders)))]
                 [names '()] [told '()])
        (cond
          [(null? paths)
           (and (pair? told)
                (string-append
                  "Skills are instructions for particular work. When a task matches the description of one, read its file first. Paths in it start at its folder.\n\n"
                  (joined (reverse told))))]
          [(read-skill (car paths))
           => (lambda (skill)
                (if (or (member (car skill) names) (not (told? session "skills" (car skill))))
                    (loop (cdr paths) names told)
                    (loop (cdr paths) (cons (car skill) names)
                      (cons (format "~a: ~a\n~a" (car skill) (cdr skill) (car paths)) told))))]
          [else (loop (cdr paths) names told)])))))
