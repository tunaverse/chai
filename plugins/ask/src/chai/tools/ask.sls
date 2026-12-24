(library (chai tools ask)
  (export ask-tool)
  (import (chezscheme) (chai plugin))

  ;; One field for each question, named by its place.
  (define (fields-of questions)
    (define (field question n)
      (define text (json-ref question "text"))
      (define choices (json-ref question "choices"))
      (unless (string? text) (error 'ask "each question must have a text"))
      (unless (or (not choices) (and (vector? choices) (for-all string? (vector->list choices))))
        (error 'ask "choices must be a list of strings"))
      (list (cons 'name (number->string n)) (cons 'text text)
        (cons 'kind (cond [(or (not choices) (equal? choices '#())) 'text] [(json-ref question "several") 'choices] [else 'choice]))
        (cons 'choices (or choices '#()))))
    (map field questions (map add1 (iota (length questions)))))

  ;; One text is all that a model answers with.
  (define (ask-the-parent call questions)
    (define (said question n)
      (define choices (json-ref question "choices"))
      (format "~a. ~a~a" n (json-ref question "text")
        (if (and (vector? choices) (> (vector-length choices) 0)) (format " (~{~a~^, ~})" (vector->list choices)) "")))
    (cond
      [(not (and (vector? questions) (> (vector-length questions) 0) (for-all pair? (vector->list questions))))
       (failed "questions must be a list of questions")]
      [else
       (fields-of (vector->list questions))
       (done
         (ask-parent! call
           (format "~{~a~^\n~}"
             (map said (vector->list questions) (map add1 (iota (vector-length questions)))))))]))

  (define (ask-questions call)
    (define given (call-argument call "questions"))
    (cond
      [(eq? (call-argument call "parent") #t) (ask-the-parent call given)]
      [(not (and (vector? given) (> (vector-length given) 0) (for-all pair? (vector->list given))))
       (failed "questions must be a list of questions")]
      [else
       (let* ([fields (fields-of (vector->list given))] [answers (ask-user! call fields)])
         (define (said field)
           (let ([answer (json-ref answers (cdr (assq 'name field)))])
             (if (vector? answer) (format "~{~a~^, ~}" (vector->list answer)) answer)))
         (done
           (if (null? (cdr fields))
               (said (car fields))
               (format "~{~a~^\n\n~}" (map (lambda (field) (format "~a\n~a" (cdr (assq 'text field)) (said field))) fields)))))]))

  (define ask-tool
    (make-agent-tool "ask"
      "Asks the user, and waits for the answers. Put all that you want to know into one call. The user can always answer in words of their own. An agent that was given its task by another can ask that one instead, with parent."
      '(("type" . "object")
        ("properties"
          ("questions" ("type" . "array")
            ("items" ("type" . "object")
              ("properties" ("text" ("type" . "string") ("description" . "The question"))
                ("choices" ("type" . "array") ("items" ("type" . "string")) ("description" . "Answers to choose from"))
                ("several" ("type" . "boolean") ("description" . "Whether more than one can be chosen")))
              ("required" . #("text"))))
          ("parent" ("type" . "boolean") ("description" . "Whether to ask the agent that gave you your task, and not the user")))
        ("required" . #("questions")))
      ask-questions #f #f '(reads-only needs-user))))
