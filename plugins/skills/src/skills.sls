#!chai
(plugin skills)
(import (chai) (sessions) (sessions places) (models) (options) (skills files))

(options:define-option folders '() (lambda (v) (and (list? v) (for-all string? v)))
  "Folders of skills beside ~/.config/chai/skills, ~/.agents/skills and .agents/skills. A relative one, such as
\".pi/skills\", is looked for in the session's folder and in each above it.")

;; The folders of a session that works in FOLDER, the nearest first. One that the user added comes before .agents/skills
;; of the same place.
(define (%places folder)
  (define-values (relative fixed)
    (partition (lambda (path) (not (memv (string-ref path 0) '(#\/ #\~))))
      (remp (lambda (path) (string=? path "")) (folders))))
  (define users
    (cons (string-append (config-folder) "/skills")
      (map (lambda (path) (full-path path "/")) (append fixed '("~/.agents/skills")))))
  (define above
    (let loop ([folder (full-path folder "/")] [found '()])
      (let* ([here (map (lambda (path) (full-path path folder)) (append relative '(".agents/skills")))]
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

(define (%skills folder) (skills-in (%places folder) %complain!))

(define (catalog folder)
  "The skills of a session that works in FOLDER: alists with name, description and path."
  (map (lambda (skill)
         `(("name" . ,(skill-name skill)) ("description" . ,(skill-description skill)) ("path" . ,(skill-path skill))))
    (%skills folder)))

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
(advice-add! sessions:expansion (lambda (next folder text) (or (%called folder text) (next folder text))))
