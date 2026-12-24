(library (login)
  (export start-login! login-address login-log browse begin! told-to-user how-ended give! stop!)
  (import (except (chezscheme) process) (json) (process) (libcurl) (support) (chai engine json) (chai engine sign-ins)
    (only (chai engine core) engine-registry) (only (chai engine registry) find-account))

  (define address #f)

  ;; The server ends when its standard input does, so with this process, or
  ;; once the collector closes what nothing refers to.
  (define (start-login! . environment)
    (let* ([p (spawn-process (or (getenv "PYTHON") "python3") '("tests/program/login.py")
                (process-options [stdin 'pipe] [stdout 'pipe] [environment (append environment (environment-variables))]))]
           [out (transcoded-port (process-stdout p) (native-transcoder))])
      (lock-object p)
      (set! address (string-append "http://127.0.0.1:" (get-line out)))))
  (define (login-address) address)

  (define client (make-http-client))
  ;; As a browser does, which goes where it is sent: the status and the text of
  ;; where it ends.
  (define (browse address)
    (let ([response (http-request client "GET" address '() #f (http-options [timeout 10000]))])
      (list (http-response-status response) (utf8->string (http-response-body response)))))
  (define (login-log) (vector->list (string->json (cadr (browse (string-append address "/log"))))))

  ;; A sign-in as a client has it. told: (KIND . FIELDS), latest first.
  (define-record-type attempt (nongenerative) (sealed #t) (fields sign-in told))
  (define begin!
    (case-lambda
      [(engine name) (begin! engine name #f)]
      [(engine name account)
       (let* ([told (box '())] [s (make-sign-in account (lambda (kind fields) (set-box! told (cons (cons kind fields) (unbox told)))))])
         (run-sign-in! engine (find-account (engine-registry engine) name) s)
         (make-attempt s told))]))
  (define (told a kind)
    (define (last) (cond [(assq kind (unbox (attempt-told a))) => cdr] [else #f]))
    (eventually (format "the sign-in is ~a: ~s" kind (unbox (attempt-told a))) last)
    (last))
  (define (told-to-user a) (told a 'shown))
  (define (how-ended a) (told a 'ended))
  (define (give! a text) (give-to-sign-in! (attempt-sign-in a) text))
  (define (stop! a) (stop-sign-in! (attempt-sign-in a))))
