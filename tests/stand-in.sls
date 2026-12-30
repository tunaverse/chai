#!chai
(plugin stand-in)
(import (chai) (sessions) (models) (options) (tables) (json) (ai) (ai conversation) (ai request) (ai reply-builder)
        (prefix (ai canceller) canceller:))

;; A message may be a script: {"steps": [[{"name", "arguments"} ...] ...],
;; "say": TEXT}. Each step is a reply with those calls. The scripts of a
;; session follow one another, and what comes next depends on nothing but the
;; messages, as with a real vendor. The word "names" in a reply stands for the
;; names of the tools it was given.

(options:define-option pause 0.01 (lambda (v) (and (real? v) (>= v 0))) "Seconds between two words of a reply.")

(options:define-option summary-seconds #f (lambda (v) (or (not v) (and (real? v) (>= v 0))))
  "Seconds a summary takes, or #f for five pauses.")

(options:define-option log #f (lambda (v) (or (not v) (string? v))) "The file to which each request is written, or #f.")

(define (%field o name default) (let ([e (assoc name o)]) (if e (cdr e) default)))

(define (%script text)
  (define (after-line i)
    (if (char=? (string-ref text i) #\newline) (substring text (+ i 1) (string-length text)) (after-line (+ i 1))))
  (cond
    [(%starts? text "[From ") (%steps (after-line 0))]
    [(%starts? text "[Summary ") (%steps (%without-note (after-line 0)))]
    [else (%steps text)]))
;; A summary ends with a note of compaction's, which is no part of the script.
(define (%without-note text)
  (let ([start "\n\n(What this summary leaves out"])
    (let look ([i 0])
      (cond
        [(> (+ i (string-length start)) (string-length text)) text]
        [(string=? (substring text i (+ i (string-length start))) start) (substring text 0 i)]
        [else (look (+ i 1))]))))
(define (%starts? text start)
  (let ([n (string-length start)]) (and (>= (string-length text) n) (string=? (substring text 0 n) start))))
(define (%steps text)
  (guard (c [(json-error? c) (list (format "You said: ~a" text))])
    (let ([script (string->json text)])
      (if (and (pair? script) (assoc "say" script))
          (if (eq? (%field script "say" "") 'null)
              '()
              (append (vector->list (%field script "steps" '#())) (list (%field script "say" ""))))
          (list (format "You said: ~a" text))))))

(define (%contains? text part)
  (let ([n (string-length part)])
    (let look ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? (substring text i (+ i n)) part) (look (+ i 1)))))))

(define (%check! ok? rule) (unless ok? (errorf 'stand-in "BROKEN: ~a" rule)))

;; The steps that are left, after the rules a vendor has were checked.
(define (%left messages)
  (let loop ([messages messages] [owed '()] [steps '()])
    (if (null? messages)
        (begin (%check! (null? owed) "a call has no result") steps)
        (let* ([m (car messages)] [role (%field m "role" "")] [text (%field m "text" "")])
          (cond
            [(string=? role "result")
             (%check! (and (pair? owed) (string=? (car owed) (%field m "call" "")))
               "a result is not that of the next call")
             (loop (cdr messages) (cdr owed) steps)]
            [(string=? role "assistant")
             (%check! (null? owed) "a call has no result")
             (loop (cdr messages) (map (lambda (c) (%field c "id" "")) (vector->list (%field m "calls" '#())))
               (if (null? steps) '() (cdr steps)))]
            [else
             (%check! (null? owed) "a call has no result")
             (loop (cdr messages) '() (append (remp string? steps) (%script text)))])))))

(define (%words text)
  (let loop ([i 0] [from 0] [words '()])
    (cond
      [(= i (string-length text)) (reverse (if (= i from) words (cons (substring text from i) words)))]
      [(char=? (string-ref text i) #\space) (loop (+ i 1) (+ i 1) (cons (substring text from (+ i 1)) words))]
      [else (loop (+ i 1) from words)])))

(define (%entries text)
  (let loop ([i 0] [from 0] [found '()])
    (cond
      [(= i (string-length text)) (reverse (cons (substring text from i) found))]
      [(and (char=? (string-ref text i) #\[) (>= i 2) (string=? (substring text (- i 2) i) "\n\n"))
       (loop (+ i 1) i (cons (substring text from (- i 2)) found))]
      [else (loop (+ i 1) from found)])))

;; A summary of a script is what is left of it.
(define (%summary text)
  (let ([left (fold-left
                (lambda (steps entry)
                  (cond
                    [(%starts? entry "[User]: ")
                     (append (remp string? steps) (%script (substring entry 8 (string-length entry))))]
                    [(and (%starts? entry "[Agent]: ") (pair? steps)) (cdr steps)]
                    [else steps]))
                '() (%entries text))])
    (json->string `(("steps" . ,(list->vector (remp string? left))) ("say" . ,(or (find string? left) 'null))))))

(define (%log! request)
  (when (log)
    (call-with-port (open-file-output-port (log) (file-options no-fail no-truncate append) (buffer-mode block))
      (lambda (out)
        (put-bytevector out
          (call-with-bytevector-output-port (lambda (out) (json-write request out) (put-u8 out 10))))))))

(define (%size messages)
  (define (of-call c)
    (fold-left (lambda (n a) (+ n (if (string? (cdr a)) (string-length (cdr a)) 5))) 40 (%field c "arguments" '())))
  (fold-left (lambda (n m)
               (fold-left (lambda (n c) (+ n (of-call c))) (+ n (string-length (%field m "text" "")))
                 (vector->list (%field m "calls" '#()))))
    0 (vector->list messages)))

(define (%text-of parts)
  (apply string-append (map (lambda (part) (if (equal? (%field part "type" "") "text") (%field part "text" "") "")) (vector->list parts))))

;; A message as the tests look at it.
(define (%plain message)
  (let* ([json (message->json message)] [role (%field json "role" "")])
    (cond
      [(string=? role "assistant")
       (let ([parts (vector->list (%field json "parts" '#()))])
         `(("role" . "assistant") ("text" . ,(%text-of (%field json "parts" '#())))
           ("calls" . ,(list->vector
                         (map (lambda (p)
                                `(("id" . ,(%field p "id" "")) ("name" . ,(%field p "name" ""))
                                  ("arguments" . ,(string->json (%field p "arguments" "{}")))))
                           (filter (lambda (p) (equal? (%field p "type" "") "tool-call")) parts))))))]
      [(string=? role "tool")
       `(("role" . "result") ("call" . ,(%field json "call-id" "")) ("name" . ,(%field json "name" ""))
         ("text" . ,(%text-of (%field json "parts" '#()))))]
      [else
       (let ([pictures (filter (lambda (p) (equal? (%field p "type" "") "image")) (vector->list (%field json "parts" '#())))])
         `(("role" . ,role) ("text" . ,(%text-of (%field json "parts" '#())))
           ,@(if (null? pictures) '() `(("images" . ,(length pictures))))))])))

;; The number of the request that is being answered: the last that the session asked.
(define (%asked session)
  (fold-left (lambda (found r) (if (string=? (vector-ref r 1) "asked") (vector-ref r 0) found)) 'null (sessions:records session 0)))

(define (%answer request)
  (let* ([session (or (request-session request) "")]
         [messages (map %plain (request-messages request))]
         [summary? (exists (lambda (part) (%starts? part "You summarise")) (request-system request))])
    (%log! `(("session" . ,session) ("asked" . ,(if summary? 'null (%asked session))) ("messages" . ,(list->vector messages))))
    (if summary?
        (let ([text (%summary (%field (car messages) "text" ""))])
          (let ([ns (exact (round (* (or (summary-seconds) (* 5 (pause))) 1000000000)))])
            (sleep (make-time 'time-duration (mod ns 1000000000) (div ns 1000000000))))
          (when (%contains? (%field (car messages) "text" "") "fail-the-summary")
            (errorf 'stand-in "the vendor is out of order"))
          (%build request (list text) '() (div (string-length text) 4)))
        (let* ([steps (%left messages)]
               [step (if (null? steps) "Nothing is left to do." (car steps))]
               [text (if (string? step) step "I will use my tools for this.")]
               [calls (if (string? step) '() (vector->list step))]
               [names (map (lambda (tool) (tool-name tool)) (request-tools request))])
          (when (equal? step "fail") (errorf 'stand-in "the vendor is out of order"))
          (%build request
            (map (lambda (word) (if (string=? word "names ") (format "~a " names) word)) (%words text))
            calls (div (+ (string-length text) (%size (list->vector messages))) 4))))))

(define (%build request words calls tokens)
  (define canceller (request-canceller request))
  (define builder
    (make-reply-builder (make-origin 'stand-in "stand-in" "none" (request-model request)) (request-on-event request)))
  (define (cancelled?) (and canceller (canceller:cancelled? canceller)))
  (begin-text! builder 0)
  (for-each
    (lambda (word)
      (unless (cancelled?)
        (let ([ns (exact (round (* (pause) 1000000000)))])
          (when (> ns 0) (sleep (make-time 'time-duration (mod ns 1000000000) (div ns 1000000000)))))
        (append-part! builder 0 word)))
    words)
  (end-part! builder 0)
  (cond
    [(cancelled?) (cancel-reply! builder)]
    [else
     (for-each
       (lambda (call i)
         (begin-tool-call! builder i (format "call-~a" i) (%field call "name" ""))
         (append-part! builder i (json->string (%field call "arguments" '())))
         (end-part! builder i))
       calls (map (lambda (i) (+ i 1)) (iota (length calls))))
     (set-stop! builder (if (null? calls) 'end 'tool-calls) "stop")
     (set-usage! builder (make-usage tokens 0 0 0 0 '()))
     (reply-with-cost (finish-reply! builder) (/ tokens 1000000.0))]))

(define %provider (make-provider "stand-in" %answer))
(tables:set! models:providers "stand-in" (lambda () %provider))
