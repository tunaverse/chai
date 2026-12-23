(library (chai instructions)
  (export identity surroundings add-context-files! add-skills! read-skill)
  (import (chezscheme) (chai plugin) (chai front-matter) (chai paths))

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
              "")))))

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
    (register-prompt-section! "context-files" (context-files settings-folder)))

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

  ;; Each (NAME DESCRIPTION . PATH) that a session in FOLDER can have. FOLDERS
  ;; are the user's own, and PROJECTS gives, for a session's folder, those of
  ;; projects there, the nearest first. Of two skills with one name, the first
  ;; counts.
  (define (skills-for folder folders projects)
    (let loop ([paths
                (apply append
                  (map skills-in
                    (append (map (lambda (folder) (in-folder folder ".agents/skills")) (if folder (projects folder) '()))
                      folders)))]
               [found '()])
      (cond
        [(null? paths) (reverse found)]
        [(read-skill (car paths))
         => (lambda (skill)
              (loop (cdr paths)
                (if (assoc (car skill) found) found (cons (cons* (car skill) (cdr skill) (car paths)) found))))]
        [else (loop (cdr paths) found)])))

  (define (skills-of session folders projects)
    (filter (lambda (skill) (told? session "skills" (car skill))) (skills-for (session-folder session) folders projects)))

  (define (skills-list folders projects)
    (lambda (session)
      (let ([skills (skills-of session folders projects)])
        (and (pair? skills)
             (string-append
               "Skills are instructions for particular work. When a task matches the description of one, read its file first. Paths in it start at its folder.\n\n"
               (joined (map (lambda (skill) (format "~a: ~a\n~a" (car skill) (cadr skill) (cddr skill))) skills)))))))

  (define (add-skills! folders projects)
    (register-setting! 'skills '(agent) names?)
    (register-prompt-section! "skills" (skills-list folders projects))
    ;; For clients: those of a session, those that one in a folder would have,
    ;; or the user's own.
    (register-method! "skills"
      (lambda (params)
        (define session (json-ref params "session"))
        (define skills
          (if session
              (skills-of (or (session-named session) (error #f "there is no such session" session)) folders projects)
              (skills-for (let ([folder (json-ref params "folder")]) (and folder (plain-path folder))) folders projects)))
        (list
          (cons "skills"
            (list->vector
              (map (lambda (skill) (list (cons "name" (car skill)) (cons "description" (cadr skill)) (cons "path" (cddr skill))))
                   skills))))))))
