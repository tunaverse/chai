#!chai
(import (chai) (test) (skills files))

(define root (format "~a/skills-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id)))

(define (folders! path)
  (unless (file-directory? path)
    (folders! (path-parent path))
    (mkdir path)))

(define (write! name . lines)
  (let ([folder (string-append root "/" name)])
    (folders! folder)
    (call-with-output-file (string-append folder "/SKILL.md")
      (lambda (out) (for-each (lambda (line) (put-string out line) (put-char out #\newline)) lines))
      'replace)))

(define (found . places)
  (define complaints '())
  (define skills
    (skills-in (map (lambda (place) (string-append root "/" place)) places)
      (lambda (text) (set! complaints (cons text complaints)))))
  (values (map (lambda (s) (list (skill-name s) (skill-description s) (skill-manual? s))) skills)
    skills complaints))

(test "the head of a skill is read in each form that agents write"
  (write! "a/plain" "---" "name: plain" "description: Does a thing. # not a comment" "---" "Body.")
  (write! "a/colon" "---" "name: colon" "description: For the owner: plain words." "---")
  (write! "a/folded" "---" "name: folded" "description: >" "  One line" "  and another." "" "metadata:"
    "  version: \"2\"" "---")
  (write! "a/quoted" "---" "description: \"Say \\\"yes\\\": \\u00e9\"" "disable-model-invocation: true" "---")
  (write! "a/single" "---" "name: 'single'" "description:" "  'It''s" "  here.'" "---")
  (write! "a/windows" "\xfeff;---\r" "name: windows\r" "description: Lines of another system.\r" "---\r")
  (let-values ([(list skills complaints) (found "a")])
    (check-equal?
      '(("colon" "For the owner: plain words." #f)
        ("folded" "One line and another." #f)
        ("plain" "Does a thing. # not a comment" #f)
        ("quoted" "Say \"yes\": \xe9;" #t)
        ("single" "It's here." #f)
        ("windows" "Lines of another system." #f))
      list)
    (check-equal? '() complaints)
    (check-equal? "Body." (skill-text (skill-path (caddr skills))))))

(test "of two skills with one name the nearer is taken, and only a difference is told"
  (write! "near/one" "---" "name: one" "description: Near." "---")
  (write! "far/one" "---" "name: one" "description: Far." "---")
  (write! "copy/one" "---" "name: one" "description: Near." "---")
  (let-values ([(list skills complaints) (found "near" "copy")])
    (check-equal? '(("one" "Near." #f)) list)
    (check-equal? '() complaints))
  (let-values ([(list skills complaints) (found "near" "far")])
    (check-equal? '(("one" "Near." #f)) list)
    (check-equal? 1 (length complaints))))

(test "a skill lies at any depth, none below another, and one without a description is none"
  (write! "deep/group/inner" "---" "description: Inner." "---")
  (write! "deep/group/inner/examples" "---" "description: Part of inner." "---")
  (write! "deep/.hidden" "---" "description: Hidden." "---")
  (write! "deep/bare" "No head.")
  (let-values ([(list skills complaints) (found "deep" "nowhere")])
    (check-equal? '(("inner" "Inner." #f)) list)
    (check-equal? 1 (length complaints))))
