;;; What a model is asked when a summary is wanted, and what a compaction keeps
;;; as it is.
(library (chai compaction)
  (export add-compaction!)
  (import (chezscheme) (ai) (chai plugin))

  (define summary-system
    "You summarise a conversation between a user and an agent, given as text. Answer nothing asked in it. Write only the summary.")

  (define compaction-request
    "Summarise the conversation so far for whoever continues it: the goal, what was decided and why, what was done, the state of the files, and what is left to do.")

  (define branch-request
    "The user goes back to an earlier point of a conversation and leaves what follows. Summarise this part for whoever goes on from there: what was asked, what was learnt or decided and why, which files were read and changed, and what was left undone.")

  ;;; ---------------------------------------------------------------- what is kept

  (define image-size 4000)
  (define (parts-size parts)
    (apply + (map (lambda (part) (if (text? part) (string-length (text-content part)) image-size)) parts)))
  (define (message-size m)
    (cond
      [(user-message? m) (parts-size (user-message-parts m))]
      [(tool-result? m) (parts-size (tool-result-parts m))]
      [(instruction? m) (string-length (instruction-text m))]
      [(reply? m)
       (apply +
         (map (lambda (part)
                (cond
                  [(text? part) (string-length (text-content part))]
                  [(tool-call? part) (string-length (tool-call-arguments-text part))]
                  [else 0]))
              (reply-parts m)))]
      [else 0]))

  (define (get item name) (cdr (assq name item)))
  (define (size item) (message-size (get item 'message)))
  (define (place? item) (memq (get item 'kind) '(user reply)))

  (define characters-per-token 7/2)
  (define tokens-kept 20000)

  ;; The id of the item from which to keep all as it is: the earliest place
  ;; that leaves after it no more than TOKENS, or than a third of the text;
  ;; else the latest one. A place is before a reply or what the user said, and
  ;; so never between a call and its result; and not the first of them, as
  ;; nothing would be left to summarise.
  (define (kept-from items tokens)
    (define limit (min (* characters-per-token tokens) (div (apply + (map size items)) 3)))
    (define first (get (find place? items) 'id))
    (let loop ([rest (reverse items)] [after 0] [kept #f])
      (if (or (null? rest) (and kept (> after limit)))
          kept
          (let ([after (+ after (size (car rest)))] [id (get (car rest) 'id)])
            (loop (cdr rest) after
              (if (and (place? (car rest)) (not (equal? id first)) (or (not kept) (<= after limit))) id kept))))))

  (define (until id items)
    (if (or (null? items) (equal? (get (car items) 'id) id)) '() (cons (car items) (until id (cdr items)))))

  ;;; ---------------------------------------------------------------- the conversation as text

  (define longest-result 2000)
  (define (shortened text)
    (let ([n (string-length text)])
      (if (> n longest-result)
          (format "~a [~a characters left out]" (substring text 0 longest-result) (- n longest-result))
          text)))

  (define (words parts)
    (apply string-append
      (map (lambda (part)
             (cond [(text? part) (text-content part)] [(image? part) "(image)"] [(document? part) "(document)"] [else ""]))
           parts)))

  ;; A model that is sent the conversation itself, with a request to
  ;; summarise it, answers the question that the conversation ends with, or
  ;; calls the tool it asks for. As text there is nothing to answer.
  (define (transcript messages)
    (define (said who text) (if (string=? text "") "" (format "[~a]: ~a\n\n" who text)))
    (define (reply-part part)
      (cond
        [(text? part) (said "Agent" (text-content part))]
        [(tool-call? part) (said (string-append "Agent calls " (tool-call-name part)) (tool-call-arguments-text part))]
        [else ""]))
    (apply string-append
      (map (lambda (m)
             (cond
               [(user-message? m) (said "User" (words (user-message-parts m)))]
               [(instruction? m) (said "Program" (instruction-text m))]
               [(tool-result? m) (said (string-append "Result of " (tool-result-name m)) (shortened (words (tool-result-parts m))))]
               [(reply? m) (apply string-append (map reply-part (reply-parts m)))]
               [else ""]))
           messages)))

  ;;; ---------------------------------------------------------------- the plugin

  (define (summary session asked)
    (define items (get asked 'items))
    (define earlier (get asked 'earlier))
    (define (request text items)
      (define messages (map (lambda (i) (get i 'message)) items))
      (list 'ask summary-system
        (format "~a~@[\n\n~a~]\n\n~a" text (get asked 'words)
          (transcript
            (if earlier (cons (user-message (string-append "Summary of the conversation so far:\n" earlier)) messages) messages)))))
    (if (eq? (get asked 'why) 'branch)
        (list (request branch-request items))
        (let ([kept (kept-from items (or (session-setting session 'compaction-keep) tokens-kept))])
          (list (cons 'kept kept) (request compaction-request (until kept items))))))

  (define (add-compaction!)
    (register-setting! 'compaction-keep '(session message) (lambda (tokens) (and (fixnum? tokens) (> tokens 0))))
    (register-hook! 'summary "compaction" summary)))
