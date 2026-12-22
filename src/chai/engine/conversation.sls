(library (chai engine conversation)
  (export conversation json->tool summary-system summary-request branch-summary-request transcript
    news-parts)
  (import (chezscheme) (ai) (chai engine json) (chai engine files) (chai engine state))

  (define (json->tool value)
    (make-tool (json-ref value "name") (json-ref value "description") (json-ref value "parameters")))

  (define summary-heading "Summary of the conversation so far:\n")
  (define removed-text "What was said here was removed by the user.")

  ;; Vendors refuse two replies in a row, and a conversation that begins with
  ;; one, which a message that is hidden can leave.
  (define (with-turns-of-the-user messages)
    (let loop ([rest messages] [model-spoke? #t])
      (cond
        [(null? rest) '()]
        [(reply? (car rest))
         (if model-spoke?
             (cons* (user-message removed-text) (car rest) (loop (cdr rest) #t))
             (cons (car rest) (loop (cdr rest) #t)))]
        [else
         (cons (car rest)
           (loop (cdr rest) (and model-spoke? (not (user-message? (car rest))) (not (tool-result? (car rest))))))])))

  ;; What the model is sent, of the records after number FROM and before
  ;; number TO; #f for no bound. FOLDER is where the files are.
  (define (conversation folder s from to)
    (define (sent-reply i)
      (if (< (item-n i) (state-cut s))
          (car (without-reasoning (list (item-value i))))
          (item-value i)))
    (define (message i)
      (define value (item-value i))
      (case (item-kind i)
        [(user command news) (user-message (parts->content folder value))]
        [(instruction told left) (instruction value)]
        [(tools)
         (let ([added (items (json-ref value "added"))])
           (tools-changed (map json->tool added)
             (remp (lambda (name) (tool-named name added)) (items (json-ref value "removed")))))]
        [(effort) (effort-changed (string->symbol value))]
        [(result)
         (tool-result (vector-ref value 0) (parts->content folder (vector-ref value 1))
           (vector-ref value 2))]
        [else (sent-reply i)]))
    (define context (state-context s))
    (define summary
      (and context (or (not from) (> (context-n context) from)) (context-summary context)))
    (let loop ([rest (state-items s)] [messages '()])
      (cond
        [(null? rest)
         (let ([messages
                (if summary (cons (user-message (string-append summary-heading summary)) messages) messages)])
           (if from messages (with-turns-of-the-user messages)))]
        [(or (and to (>= (item-n (car rest)) to)) (and from (<= (item-n (car rest)) from)))
         (loop (cdr rest) messages)]
        [else (loop (cdr rest) (cons (message (car rest)) messages))])))

  ;; As the model is told of work: RECORD is the work-ended, or the
  ;; work-asked. ANSWERED? is whether a question has its answer by now.
  (define (news-parts news record answered?)
    (define (text->part text) (object (field "type" "text") (field "text" text)))
    (if (eq? (news-about news) 'ended)
        (let* ([parts (items (json-ref record "parts"))]
               [first (and (pair? parts) (equal? (json-ref (car parts) "type") "text") (car parts))]
               [heading (format "[~a has ended: ~a]\n" (news-work news) (json-ref record "outcome"))])
          (list->vector
            (if first
                (cons (replace-fields first (field "text" (string-append heading (json-ref first "text")))) (cdr parts))
                (cons (text->part heading) parts))))
        (vector
          (text->part
            (apply string-append
              (format (if answered? "[~a asked, and has its answer by now]" "[~a asks you, and waits for your answer]")
                (news-work news))
              (map (lambda (q) (string-append "\n" (json-ref q "text"))) (items (json-ref record "questions"))))))))

  (define summary-system
    "You summarise a conversation between a user and an agent, given as text. Answer nothing asked in it. Write only the summary.")

  (define summary-request
    "Summarise the conversation so far for whoever continues it: the goal, what was decided and why, what was done, the state of the files, and what is left to do.")

  (define branch-summary-request
    "The user goes back to an earlier point of a conversation and leaves what follows. Summarise this part for whoever goes on from there: what was asked, what was learnt or decided and why, which files were read and changed, and what was left undone.")

  (define longest-result 2000)

  (define (shortened text)
    (let ([n (string-length text)])
      (if (> n longest-result)
          (format "~a [~a characters left out]" (substring text 0 longest-result)
            (- n longest-result))
          text)))

  (define (words parts)
    (apply string-append
      (map (lambda (part)
             (cond
               [(text? part) (text-content part)]
               [(image? part) "(image)"]
               [(document? part) "(document)"]
               [else ""]))
           parts)))

  ;; A model that is sent the conversation itself, with a request to
  ;; summarise it, answers the question that the conversation ends with, or
  ;; calls the tool it asks for. As text there is nothing to answer.
  (define (transcript messages)
    (define (said who text) (if (string=? text "") "" (format "[~a]: ~a\n\n" who text)))
    (define (reply-part part)
      (cond
        [(text? part) (said "Agent" (text-content part))]
        [(tool-call? part)
         (said (string-append "Agent calls " (tool-call-name part)) (tool-call-arguments-text part))]
        [else ""]))
    (apply string-append
      (map (lambda (m)
             (cond
               [(user-message? m) (said "User" (words (user-message-parts m)))]
               [(instruction? m) (said "Program" (instruction-text m))]
               [(tool-result? m)
                (said (string-append "Result of " (tool-result-name m))
                  (shortened (words (tool-result-parts m))))]
               [(reply? m) (apply string-append (map reply-part (reply-parts m)))]
               [else ""]))
           messages))))
