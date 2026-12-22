;;; A provider with a script in place of a model. What it answers depends on
;;; the conversation alone, so that it goes on after a restart as a model
;;; would: it looks for the last user's message that the script knows, and
;;; gives the reply whose place is the number of replies since.
(library (scripted)
  (export make-script script-provider script-requests forget-requests! shown shown-item)
  (import (chezscheme) (json) (ai) (ai format))

  (define-record-type script (nongenerative) (sealed #t)
    (fields mutex lines summary (mutable requests) attempts)
    (protocol
      (lambda (new)
        (case-lambda
          [(lines) (new (make-mutex) lines '("SUMMARY") '() (make-hashtable equal-hash equal?))]
          [(lines summary)
           (new (make-mutex) lines summary '() (make-hashtable equal-hash equal?))]))))

  ;; LINES: ((WHAT-THE-USER-SAID REPLY ...) ...). A REPLY is a string or a list
  ;; of:
  ;;   "text"                      said
  ;;   (call NAME (KEY . VALUE) ...)
  ;;   (raw-call NAME TEXT)        with arguments as given
  ;;   (think "text")
  ;;   (slowly N MS)               N words, MS apart
  ;;   (stop REASON)
  ;;   (fail KIND MESSAGE RETRYABLE? [WAIT])   WAIT in ms, 1 when absent
  ;;   (tries REPLY ...)           one for each time it is asked, the last for the rest
  ;;   (do THUNK)
  ;; SUMMARY is the REPLY to a request for a summary.
  (define (script-provider script)
    (make-provider "scripted" (lambda (request) (answer script request))))

  (define (text-of message)
    (apply string-append (map text-content (filter text? (user-message-parts message)))))

  (define (summary-request? request)
    (let ([system (request-system request)])
      (and (pair? system)
           (let ([first "You summarise"])
             (and (>= (string-length (car system)) (string-length first))
                  (string=? first (substring (car system) 0 (string-length first))))))))

  (define (script-line script request)
    (if (summary-request? request)
        (values "a summary" (script-summary script))
        (let loop ([rest (reverse (request-messages request))] [replies 0])
          (cond
            [(null? rest) (values "" (list "ok"))]
            [(reply? (car rest)) (loop (cdr rest) (+ replies 1))]
            [(and (user-message? (car rest)) (assoc (text-of (car rest)) (script-lines script)))
             => (lambda (line)
                  (values (cons (car line) replies)
                    (if (< replies (length (cdr line))) (list-ref (cdr line) replies) (list "ok"))))]
            [(user-message? (car rest))
             (values (text-of (car rest)) (list (string-append "ok " (text-of (car rest)))))]
            [else (loop (cdr rest) replies)]))))

  (define (attempt! script request key)
    (with-mutex (script-mutex script)
      (let* ([key (cons (request-session request) key)]
             [n (hashtable-ref (script-attempts script) key 0)])
        (hashtable-set! (script-attempts script) key (+ n 1))
        n)))

  (define (pick-try reply n)
    (if (and (pair? reply) (pair? (car reply)) (eq? (caar reply) 'tries))
        (let ([tries (cdar reply)]) (list-ref tries (min n (- (length tries) 1))))
        reply))

  (define (answer script request)
    (define builder
      (make-reply-builder (reply-origin-for "scripted" request)
        (or (request-on-event request) (lambda (event) (void)))))
    (define canceller (request-canceller request))
    (with-mutex (script-mutex script)
      (script-requests-set! script (cons request (script-requests script))))
    (let-values ([(key reply) (script-line script request)])
      (define chosen (pick-try reply (attempt! script request key)))
      (define stop 'end)
      (define failure #f)
      (define (stopped?) (and canceller (cancelled? canceller)))
      (define (say! place part)
        (cond
          [(string? part)
           (begin-text! builder place)
           (append-part! builder place part)
           (end-part! builder place)]
          [else
           (case (car part)
             [(call)
              (begin-tool-call! builder place "call_0" (cadr part))
              (append-part! builder place (json->string (cddr part)))
              (end-part! builder place)]
             [(raw-call)
              (begin-tool-call! builder place "call_0" (cadr part))
              (append-part! builder place (caddr part))
              (end-part! builder place)]
             [(think)
              (begin-reasoning! builder place)
              (append-part! builder place (cadr part))
              (set-part-data! builder place '(("signature" . "s")))
              (end-part! builder place)]
             [(slowly)
              (begin-text! builder place)
              (let loop ([i 0])
                (unless (or (= i (cadr part)) (stopped?))
                  (append-part! builder place (format "word~a " i))
                  (sleep (make-time 'time-duration (* 1000000 (caddr part)) 0))
                  (loop (+ i 1))))
              (unless (stopped?) (end-part! builder place))]
             [(stop) (set! stop (cadr part))]
             [(fail)
              (set! failure
                (make-failure (cadr part) (caddr part) #f (cadddr part)
                  (and (cadddr part) (if (pair? (cddddr part)) (car (cddddr part)) 1))))]
             [(do) ((cadr part))]
             [else (error 'scripted "unknown part" part)])]))
      (for-each say! (iota (length (if (string? chosen) (list chosen) chosen)))
        (if (string? chosen) (list chosen) chosen))
      (set-usage! builder (make-usage 10 1 2 5 #f #f))
      (cond
        [(stopped?) (cancel-reply! builder)]
        [failure (fail-reply! builder failure)]
        [else (set-stop! builder stop "scripted") (finish-reply! builder)])))

  (define (forget-requests! script) (with-mutex (script-mutex script) (script-requests-set! script '())))

  ;; What a request showed the model, readably: a string for what the user
  ;; said, and otherwise (reply "text" CALLED ...), (result "text" ERROR?),
  ;; (told "text"), (tools ADDED REMOVED) or (effort LEVEL).
  (define (shown request) (map shown-item (request-messages request)))
  (define (texts parts)
    (apply string-append
      (map (lambda (p) (cond [(text? p) (text-content p)] [(image? p) "<image>"] [else ""])) parts)))
  (define (shown-item m)
    (cond
      [(user-message? m) (texts (user-message-parts m))]
      [(reply? m) (cons* 'reply (reply-text m) (map tool-call-name (filter tool-call? (reply-parts m))))]
      [(tool-result? m) (list 'result (texts (tool-result-parts m)) (tool-result-error? m))]
      [(instruction? m) (list 'told (instruction-text m))]
      [(tools-changed? m)
       (list 'tools (map tool-name (tools-changed-added m)) (tools-changed-removed m))]
      [else (list 'effort (effort-changed-effort m))])))
