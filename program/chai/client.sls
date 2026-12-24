(library (chai client)
  (export connect hello call ask! hang-up! next-news refused? refused-message ended?
    other-protocol? engine-pid engine-problem failed-plugins)
  (import (chezscheme) (json) (net) (net unix) (chai engine json) (chai engine errors)
    (chai engine rpc))

  (define-record-type connection (nongenerative) (sealed #t)
    (fields socket in (mutable last-id) (mutable news) (mutable greeting)))

  (define-condition-type &refused &error make-refused refused? (code refused-code))
  (define-condition-type &ended &error make-ended engine-ended?)
  ;; What a connection meets when the engine ends or is killed.
  (define (ended? c) (or (engine-ended? c) (i/o-error? c)))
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
              [(eof-object? b)
               (raise (condition (make-ended) (make-message-condition "Chai has ended")))]
              [(fx= b 10) (bytevector->json (take))]
              [else (put-u8 out b) (loop)]))))))

  ;; What comes of it is among the news.
  (define (ask! connection method params)
    (let ([id (+ (connection-last-id connection) 1)])
      (connection-last-id-set! connection id)
      (socket-send (connection-socket connection) (request-line id method params))
      id))

  (define (call connection method params)
    (let ([id (ask! connection method params)])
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

  (define (engine-pid connection) (json-ref (connection-greeting connection) "pid"))
  (define (engine-problem connection) (json-ref (connection-greeting connection) "problem"))
  ;; (NAME . WHY) of each.
  (define (failed-plugins connection)
    (map (lambda (p) (cons (json-ref p "name") (json-ref p "problem")))
         (items (json-ref (connection-greeting connection) "failed-plugins")))))
