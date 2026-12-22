(import (chezscheme) (test) (support) (scripted) (chai engine) (only (chai engine system) path-join ensure-folder!)
  (chai instructions))

(define (put! path text)
  (ensure-folder! (path-parent path))
  (call-with-output-file path (lambda (out) (display text out)) 'truncate))

;; What a new session's model is told, and what went wrong.
(define (told folder project . agent)
  (define settings (path-join folder "settings"))
  (call-with-engine folder
    (scripted-plugins (make-script '())
      (lambda () (register-prompt-section! "identity" identity))
      (lambda () (register-prompt-section! "environment" surroundings))
      (lambda () (register-prompt-section! "context-files" (context-files settings)))
      (lambda ()
        (register-prompt-section! "skills" (skills-list (list (path-join settings "skills")) (lambda (folder) (list folder))))))
    (lambda (engine)
      (let ([s (create-session! engine project (if (null? agent) '() `((agent . ((name . "a") ,@agent)))))])
        (say engine s "x")
        (let ([context (last-body engine s "context-opened")])
          (values (sections-of context) (get context "problems")))))))

(define (place-of text part)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length part)) (string-length text)) (error 'place-of "it is not there" part)]
      [(string=? (substring text i (+ i (string-length part))) part) i]
      [else (loop (+ i 1))])))

(define-syntax with-folder
  (syntax-rules ()
    [(_ folder body ...)
     (let ([folder (new-folder)])
       (dynamic-wind void (lambda () body ...) (lambda () (remove-folder folder))))]))

(test "the model is told the folder and the day, and what each AGENTS.md says, the nearest last"
  (with-folder folder
    (let ([project (path-join folder "a/b")])
      (ensure-folder! project)
      (put! (path-join folder "settings/AGENTS.md") "for everything")
      (put! (path-join folder "a/AGENTS.md") "for a")
      (put! (path-join project "AGENTS.md") "for b")
      (let-values ([(system problems) (told folder project)])
        (check (contains? (cadr system) (format "folder is ~a," project)))
        (check (contains? (cadr system) (format "~a-" (date-year (current-date)))))
        (check (< (place-of (caddr system) "for everything") (place-of (caddr system) "for a")
                 (place-of (caddr system) "for b")))
        (check (contains? (caddr system) (format "Instructions from ~a/AGENTS.md:" project)))
        (check (not problems))))))

(test "without skills or an AGENTS.md nothing is said of them"
  (with-folder folder
    (parameterize ([current-directory folder])
      (let-values ([(system problems) (told folder "/")])
        (check (for-all (lambda (text) (not (contains? text "Skills are"))) system))))))

(test "skills are listed with where they are, and the project's own before the user's"
  (with-folder folder
    (define project (work-folder-of folder))
    (define (skill! place . lines)
      (put! (path-join folder place "SKILL.md")
        (apply string-append (map (lambda (l) (string-append l "\n")) lines))))
    (skill! "settings/skills/one" "---" "name: one" "description: The user's" "---" "text: none")
    (skill! "settings/skills/two" "---" "description: \"Says: two\"" "---")
    (skill! "settings/skills/hidden" "---" "name: hidden" "description: x" "disable-model-invocation: true" "---")
    (skill! "settings/skills/bare" "no front matter")
    (skill! "work/.agents/skills/one" "---" "name: one" "description: >" "  The project's," "  over lines" "license: x" "---")
    (let-values ([(system problems) (told folder project)])
      (let ([text (car (reverse system))])
        (check (contains? text (format "one: The project's, over lines\n~a/.agents/skills/one/SKILL.md" project)))
        (check (contains? text "two: Says: two\n"))
        (check (not (contains? text "The user's")))
        (check (not (contains? text "hidden")))
        (check (not (contains? text "bare")))))))

(test "an AGENTS.md that cannot be read is told of, and the rest is still said"
  (with-folder folder
    (put! (path-join folder "work/AGENTS.md") "x")
    (chmod (path-join folder "work/AGENTS.md") 0)
    (let-values ([(system problems) (told folder (work-folder-of folder))])
      (chmod (path-join folder "work/AGENTS.md") #o600)
      (check (contains? (cadr system) "The session's folder"))
      (check (contains? (vector-ref problems 0) "AGENTS.md")))))

(test "an agent's text takes the place of Chai's words only, and the agent names the files and skills that it is told of"
  (with-folder folder
    (define project (work-folder-of folder))
    (put! (path-join folder "settings/AGENTS.md") "for everything")
    (put! (path-join project "AGENTS.md") "for here")
    (for-each
      (lambda (name) (put! (path-join folder "settings/skills" name "SKILL.md") (format "---\ndescription: about ~a\n---\n" name)))
      '("one" "two"))
    (let-values ([(system problems) (told folder project '(text . "Mail only.") '(prompt . replace))])
      (check (not (exists (lambda (text) (contains? text "You are an agent")) system)))
      (check (contains? (car system) "The session's folder"))
      (check (contains? (cadr system) "for everything"))
      (check (contains? (caddr system) "about one"))
      (check-equal? "Mail only." (cadddr system)))
    (let-values ([(system problems) (told folder project '(skills "t*") (list 'context-files (string-append project "/*")))])
      (check (contains? (car system) "You are an agent"))
      (check (not (contains? (caddr system) "for everything")))
      (check (contains? (caddr system) "for here"))
      (check (contains? (cadddr system) "two: about two"))
      (check (not (contains? (cadddr system) "about one"))))
    (let-values ([(system problems) (told folder project '(skills) '(context-files))])
      (check-equal? 2 (length system)))))
