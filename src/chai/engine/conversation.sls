(library (chai engine conversation)
  (export conversation json->tool to-summarise news-parts)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine files) (chai engine state))

  (define (json->tool value)
    (make-tool (json-ref value "name") (json-ref value "description") (json-ref value "parameters")))

  (define summary-heading "Summary of the conversation so far:\n")
  (define removed-text "What was said here was removed by the user.")

  ;; A piece of the conversation as the model is sent it: the kind and the id
  ;; of its item, or removed and #f.
  (define-record-type piece (nongenerative) (sealed #t) (fields kind id message))

  ;; Vendors refuse two replies in a row, and a conversation that begins with
  ;; one, which a message that is hidden can leave.
  (define (with-turns-of-the-user pieces begun?)
    (let loop ([rest pieces] [model-spoke? (not begun?)])
      (if (null? rest)
          '()
          (let ([message (piece-message (car rest))])
            (if (reply? message)
                (append (if model-spoke? (list (make-piece 'removed #f (user-message removed-text))) '())
                  (cons (car rest) (loop (cdr rest) #t)))
                (cons (car rest)
                  (loop (cdr rest) (and model-spoke? (not (user-message? message)) (not (tool-result? message))))))))))

  ;; The summary that stands before what is sent of the records after number
  ;; FROM, or before all when it is #f; or #f.
  (define (summary-before s from)
    (let ([context (state-context s)])
      (and context (or (not from) (> (context-n context) from)) (context-summary context))))

  (define (pieces folder s from)
    (define (sent-reply i)
      (if (< (item-n i) (state-cut s))
          (car (without-reasoning (list (item-value i))))
          (item-value i)))
    (define (message i)
      (define value (item-value i))
      (case (item-kind i)
        [(user news) (user-message (parts->content folder value))]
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
    (define wanted (reverse (if from (filter (lambda (i) (> (item-n i) from)) (state-items s)) (state-items s))))
    (define all (map (lambda (i) (make-piece (item-kind i) (item-id i) (message i))) wanted))
    (if from all (with-turns-of-the-user all (summary-before s from))))

  ;; What the model is sent. FOLDER is where the files are.
  (define (conversation folder s)
    (define summary (summary-before s #f))
    (define messages (map piece-message (pieces folder s #f)))
    (if summary (cons (user-message (string-append summary-heading summary)) messages) messages))

  ;; Two values, for whoever is to summarise the records after number FROM, or
  ;; all when it is #f: the summary before them, or #f, and what they show the
  ;; model, oldest first, each with id, kind and message.
  (define (to-summarise folder s from)
    (values (summary-before s from)
      (map (lambda (p) (list (cons 'id (piece-id p)) (cons 'kind (piece-kind p)) (cons 'message (piece-message p))))
           (pieces folder s from))))

  ;; The model was shown the start only of what a call of its own began.
  (define (what-ended news)
    (define w (news-begun news))
    (if w
        (let ([origin (begun-origin (work-begun w))])
          (format "The ~a~@[ ~a~] ran ~a with ~a. It was called ~a and" (json-ref origin "kind")
            (and (not (equal? (json-ref origin "kind") "user")) (json-ref origin "name")) (work-tool w)
            (json->string (call-state-arguments (begun-call (work-begun w)))) (work-name w)))
        (news-work news)))

  ;; As the model is told of work: RECORD is the work-ended, or the
  ;; work-asked. ANSWERED? is whether a question has its answer by now.
  (define (news-parts news record answered?)
    (define (text->part text) (object (field "type" "text") (field "text" text)))
    (if (eq? (news-about news) 'ended)
        (let* ([parts (items (json-ref record "parts"))]
               [first (and (pair? parts) (equal? (json-ref (car parts) "type") "text") (car parts))]
               [heading (format "[~a has ended: ~a]\n" (what-ended news) (json-ref record "outcome"))])
          (list->vector
            (if first
                (cons (replace-fields first (field "text" (string-append heading (json-ref first "text")))) (cdr parts))
                (cons (text->part heading) parts))))
        (vector
          (text->part
            (apply string-append
              (format (if answered? "[~a asked, and has its answer by now]" "[~a asks you, and waits for your answer]")
                (news-work news))
              (map (lambda (q) (string-append "\n" (json-ref q "text"))) (items (json-ref record "questions")))))))))
