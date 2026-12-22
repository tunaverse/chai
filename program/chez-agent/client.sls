(library (chez-agent client)
  (export connect hello call hang-up! next-news refused? refused-message
    other-protocol? agent-pid agent-problem)
  (import (chezscheme) (json) (net) (net unix) (agent json) (agent errors) (agent rpc))

  (define protocol-version 2)

  ;; next: gives the next line as JSON, or #f at the end.
  (define-record-type connection (nongenerative) (sealed #t)
    (fields socket in (mutable last-id) (mutable news) (mutable greeting)))

  (define-condition-type &refused &error make-refused refused? (code refused-code))
  (define (refused-message c) (condition-message c))

  ;; #f when nobody answers there.
  (define (connect path)
    (guard (c [(socket-error? c) #f])
      (let ([socket (unix-connect path)])
        (make-connection socket (socket-input-port socket) 0 '() #f))))

  (define (hang-up! connection)
    (close-port (connection-in connection))
    (socket-close! (connection-socket connection)))

  (define (next-line connection)
    (let ([in (connection-in connection)])
      (let-values ([(out take) (open-bytevector-output-port)])
        (let loop ()
          (let ([b (get-u8 in)])
            (cond
              [(eof-object? b) (error 'chez-agent "the agent has ended")]
              [(fx= b 10) (bytevector->json (take))]
              [else (put-u8 out b) (loop)]))))))

  (define (call connection method params)
    (let ([id (+ (connection-last-id connection) 1)])
      (connection-last-id-set! connection id)
      (socket-send (connection-socket connection) (request-line id method params))
      (let loop ()
        (let ([message (next-line connection)])
          (cond
            [(not (eqv? (json-ref message "id") id))
             (connection-news-set! connection (append (connection-news connection) (list message)))
             (loop)]
            [(json-ref message "error")
             => (lambda (e)
                  (connection-greeting-set! connection
                    (or (json-ref e "data") (connection-greeting connection)))
                  (raise (condition (make-refused (json-ref e "code"))
                           (make-message-condition (json-ref e "message")))))]
            [else (json-ref message "result")])))))

  (define (next-news connection)
    (let ([news (connection-news connection)])
      (cond
        [(null? news) (next-line connection)]
        [else (connection-news-set! connection (cdr news)) (car news)])))

  (define (hello connection)
    (connection-greeting-set! connection
      (call connection "hello" (object (field "protocol" protocol-version)))))

  ;; A version of the program that this one cannot talk with, but can stop.
  (define (other-protocol? c) (and (refused? c) (eqv? (refused-code c) 1)))

  (define (agent-pid connection) (json-ref (connection-greeting connection) "pid"))
  (define (agent-problem connection) (json-ref (connection-greeting connection) "problem")))
