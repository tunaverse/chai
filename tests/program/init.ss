;; Providers that ask the mock vendor, which is told whose request each is.
(import (ai provider) (ai request) (ai conversation) (libcurl) (json))

(define server (string-append "http://127.0.0.1:" (getenv "MOCK_PORT")))

;; The waits of a real vendor would be most of the time that the tests take.
(define (hurried reply)
  (let ([f (reply-failure reply)])
    (if (and f (failure-retryable? f))
        (reply-with-failure reply (make-failure (failure-kind f) (failure-message f) (failure-status f) #t 20))
        reply)))

(define (register-mock! name base path)
  (register-provider! name
    (make-provider name
      (lambda (request)
        (hurried
          ((provider-answer
             (prepared (at-url base (string-append server "/" name path))
               (lambda (headers body)
                 (values (cons (cons "x-session" (request-session request)) headers) body))))
           request))))))

(register-mock! "claude" (anthropic (fixed-key "key")) "/v1")
(register-mock! "gpt" (openai (fixed-key "key")) "/v1")
(register-mock! "zai" (openai-compatible "zai" (fixed-key "key")) "/v1")

;; A key that lasts a moment and comes from a login server.
(define (log-in)
  (let ([answer
         (string->json
           (utf8->string
             (http-response-body
               (http-request (make-http-client) "POST" (string-append server "/token") '() (string->utf8 "{}")))))])
    (values (cdr (assoc "token" answer)) (cdr (assoc "lasts" answer)))))
(register-mock! "expiring" (anthropic (renewed-credential log-in)) "/v1")

(set-default-settings! '((provider . "claude") (model . "claude-opus-5-6")))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(register-hook! 'call "approval"
  (lambda (call judged)
    (let ([command (call-argument call "command")])
      (if (and (string? command) (contains? command "#approve")) (ask "May this run?") #f))))

;; Adds a line to a ledger once, whatever is killed when: the line holds the
;; call's name, so the ledger itself says whether it was added.
(define (ledger-lines path)
  (if (file-exists? path)
      (call-with-input-file path
        (lambda (in)
          (let loop ([found '()])
            (let ([line (get-line in)]) (if (eof-object? line) (reverse found) (loop (cons line found)))))))
      '()))
(define (add-line call)
  (let* ([path (string-append (call-folder call) "/ledger")]
         [entry
          (format "~a/~a ~a" (session-id (call-session call)) (call-id call) (call-argument call "line"))])
    (call-lock! call path)
    (intend! call (list (cons "path" path) (cons "entry" entry)))
    (let ([port (open-file-output-port path (file-options no-fail no-truncate append) (buffer-mode block)
                  (native-transcoder))])
      (put-string port (string-append entry "\n"))
      (close-port port))
    (done (format "The ledger has ~a lines." (length (ledger-lines path))))))
(register-tool!
  (make-agent-tool "ledger" "Adds a line to the ledger."
    '(("type" . "object") ("properties" ("line" ("type" . "string"))) ("required" . #("line"))) add-line
    (lambda (call data)
      (if (member (cdr (assoc "entry" data)) (ledger-lines (cdr (assoc "path" data))))
          (done "The line is in the ledger.")
          'not-started))))

;; Work that no model called.
(register-method! "test/begin"
  (lambda (params)
    (define (option name) (let ([value (json-ref params (symbol->string name))]) (if value (list (cons name value)) '())))
    (list
      (cons "work"
        (start-work! (session-named (json-ref params "session")) (json-ref params "tool") (json-ref params "arguments")
          (append (option 'request) (if (json-ref params "user") '((origin . user)) '())
            (let ([end (json-ref params "end")]) (if end (list (cons 'end (string->symbol end))) '()))))))))
