#!chai
(plugin skills)
(import (chai) (sessions) (sessions places) (models) (options) (skills files) (skills prompts))

(options:define-option folders '() (lambda (v) (and (list? v) (for-all string? v)))
  "Folders of skills beside ~/.config/chai/skills, ~/.agents/skills and .agents/skills. A relative one, such as
\".pi/skills\", is looked for in the session's folder and in each above it.")
(options:define-option prompt-folders '() (lambda (v) (and (list? v) (for-all string? v)))
  "Folders of prompts beside ~/.config/chai/prompts, ~/.agents/prompts and .agents/prompts. A relative one, such as
\".pi/prompts\", is looked for in the session's folder and in each above it.")

;; The folders KIND, skills or prompts, of a session that works in FOLDER, the nearest first. One that the user added
;; comes before .agents' of the same place.
(define (%places folder kind added)
  (define agents (string-append ".agents/" kind))
  (define-values (relative fixed)
    (partition (lambda (path) (not (memv (string-ref path 0) '(#\/ #\~))))
      (remp (lambda (path) (string=? path "")) added)))
  (define users
    (cons (string-append (config-folder) "/" kind)
      (map (lambda (path) (full-path path "/")) (append fixed (list (string-append "~/" agents))))))
  (define above
    (let loop ([folder (full-path folder "/")] [found '()])
      (let* ([here (map (lambda (path) (full-path path folder)) (append relative (list agents)))]
             ;; The home folder is above most sessions, and what is the user's own is not nearer for that.
             [found (append (reverse (remp (lambda (path) (member path users)) here)) found)])
        (if (string=? folder "/") (reverse found) (loop (path-parent folder) found)))))
  (append above users))

(define %complained (make-hashtable string-hash string=?))
(define %mutex (make-mutex))
;; Once each: the folders are read for every request.
(define (%complain! text)
  (when (with-mutex %mutex
          (and (not (hashtable-contains? %complained text))
               (begin (hashtable-set! %complained text #t) #t)))
    (report-warning 'skills "~a" text)))

(define (%skills folder) (skills-in (%places folder "skills" (folders)) %complain!))
(define (%prompts folder) (prompts-in (%places folder "prompts" (prompt-folders)) %complain!))

(define (commands folder)
  "What the user of a session that works in FOLDER can call by /NAME, skills and prompts: alists with name, what follows
the /; kind, skill or prompt; description; path; and for some prompts hint, what words it takes."
  (define (command name kind description path . more)
    `(("name" . ,name) ("kind" . ,kind) ("description" . ,description) ("path" . ,path) ,@more))
  (append
    (map (lambda (skill)
           (command (string-append "skill:" (skill-name skill)) "skill" (skill-description skill) (skill-path skill)))
      (%skills folder))
    (map (lambda (prompt)
           (apply command (prompt-name prompt) "prompt" (prompt-description prompt) (prompt-path prompt)
             (if (prompt-hint prompt) (list (cons "hint" (prompt-hint prompt))) '())))
      (%prompts folder))))

(define (%told s)
  (let ([offered (remp skill-manual? (%skills (sessions:about s "folder")))])
    (if (null? offered)
        '()
        (list
          (format "Skills are instructions for particular kinds of work. When a task matches the description of one, \
                   read its file with read before you begin, and follow it. Paths that it names start in its own \
                   folder.\n\n\
                   ~{~a~^\n~}"
            (map (lambda (skill)
                   (format "- ~a: ~a\n  ~a" (skill-name skill) (skill-description skill) (skill-path skill)))
              offered))))))

;; "/skill:NAME and more" as the skill's text with the rest after it, or #f when TEXT calls no skill that there is.
(define (%called folder text)
  (define start "/skill:")
  (define n (string-length text))
  (and (> n (string-length start)) (string=? (substring text 0 (string-length start)) start)
       (let* ([end (let loop ([i (string-length start)])
                     (if (or (= i n) (char-whitespace? (string-ref text i))) i (loop (+ i 1))))]
              [name (substring text (string-length start) end)]
              [rest (let loop ([i end]) (if (and (< i n) (char-whitespace? (string-ref text i))) (loop (+ i 1)) i))]
              [skill (find (lambda (skill) (string=? (skill-name skill) name)) (%skills folder))])
         (and skill
              (format "<skill name=\"~a\" location=\"~a\">\nReferences are relative to ~a.\n\n~a\n</skill>~a"
                name (skill-path skill) (path-parent (skill-path skill)) (skill-text (skill-path skill))
                (if (= rest n) "" (string-append "\n\n" (substring text rest n))))))))

(advice-add! models:system (lambda (next s) (append (next s) (%told s))))
(advice-add! sessions:expansion
  (lambda (next folder text)
    (or (%called folder text)
        (and (> (string-length text) 1) (char=? (string-ref text 0) #\/) (expand-prompt (%prompts folder) text))
        (next folder text))))
