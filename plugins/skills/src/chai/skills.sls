(library (chai skills)
  (export add-skills! read-skill)
  (import (chezscheme) (chai plugin) (chai front-matter) (chai paths) (chai context-files))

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
