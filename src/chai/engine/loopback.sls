(library (chai engine loopback)
  (export loopback-address? address-fields open-loopback)
  (import (chezscheme) (net) (net tcp) (chai engine errors) (chai engine apart) (only (chai engine system) pause!))

  (define (index-of text c from)
    (let loop ([i from])
      (cond [(= i (string-length text)) #f] [(char=? (string-ref text i) c) i] [else (loop (+ i 1))])))
  (define (from text i) (substring text i (string-length text)))
  (define (parted text c)
    (let ([i (index-of text c 0)]) (if i (values (substring text 0 i) (from text (+ i 1))) (values text #f))))

  ;; Host, port or 0, and path of an http address on this machine, or three #f.
  (define (parts-of address)
    (define scheme "http://")
    (define n (string-length scheme))
    (define (none) (values #f #f #f))
    (if (and (> (string-length address) n) (string=? (substring address 0 n) scheme))
        (let*-values ([(authority path) (parted (from address n) #\/)] [(host digits) (parted authority #\:)])
          (let ([port (if digits (and (for-all char-numeric? (string->list digits)) (string->number digits)) 0)])
            (if (and (member host '("127.0.0.1" "localhost")) (fixnum? port) (<= port 65535))
                (values host port (string-append "/" (or path "")))
                (none))))
        (none)))
  (define (loopback-address? address) (let-values ([(host port path) (parts-of address)]) (and host #t)))

  (define (decoded text)
    (define bytes (string->utf8 text))
    (define n (bytevector-length bytes))
    (define (hex-at i) (and (fx< i n) (string->number (string (integer->char (bytevector-u8-ref bytes i))) 16)))
    (let loop ([i 0] [found '()])
      (if (fx= i n)
          (bytevector->string (u8-list->bytevector (reverse found))
            (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace)))
          (let* ([byte (bytevector-u8-ref bytes i)] [high (and (fx= byte 37) (hex-at (fx+ i 1)))] [low (and high (hex-at (fx+ i 2)))])
            (cond
              [low (loop (fx+ i 3) (cons (fx+ (fx* 16 high) low) found))]
              [(fx= byte 43) (loop (fx+ i 1) (cons 32 found))]
              [else (loop (fx+ i 1) (cons byte found))])))))

  (define (split text c)
    (let-values ([(first rest) (parted text c)]) (cons first (if rest (split rest c) '()))))

  (define (address-fields address)
    (let*-values ([(whole fragment) (parted address #\#)] [(path query) (parted whole #\?)])
      (map (lambda (field) (let-values ([(name value) (parted field #\=)]) (cons (decoded name) (decoded (or value "")))))
           (remp (lambda (field) (string=? field "")) (split (or query "") #\&)))))

  (define longest-head 65536)
  (define head-patience 10)
  (define most-connections 16)

  (define (whole-head? text)
    (let loop ([i 0])
      (and (<= (+ i 4) (string-length text)) (or (string=? (substring text i (+ i 4)) "\r\n\r\n") (loop (+ i 1))))))
  ;; The first line of a request, or #f. All of its head is read, as the system
  ;; would drop the answer if the connection were closed before.
  (define (request-line socket)
    (define deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 head-patience)))
    (let loop ([text ""])
      (define left (time-difference deadline (current-time 'time-monotonic)))
      (cond
        [(whole-head? text) (let-values ([(line rest) (parted text #\return)]) line)]
        [(or (> (string-length text) longest-head) (< (time-second left) 0)) #f]
        [else
         (let ([bytes (socket-receive socket 4096 (+ 1 (time-second left)))])
           (and (not (eof-object? bytes)) (loop (string-append text (bytevector->string bytes (make-transcoder (latin-1-codec) (eol-style none)))))))])))

  (define (respond socket status text)
    (define body (string->utf8 (string-append text "\n")))
    (socket-send socket
      (string->utf8
        (format "HTTP/1.1 ~a\r\ncontent-type: text/plain; charset=utf-8\r\ncontent-length: ~a\r\ncache-control: no-store\r\nconnection: close\r\n\r\n"
          status (bytevector-length body)))
      head-patience)
    (socket-send socket body head-patience))

  ;; Answers at ADDRESS, which loopback-address? is true of, or at any free port
  ;; when it has none. TAKE gets the fields of each request there, and gives #f,
  ;; or why they are not wanted. Gives the address with its port, and what
  ;; closes it.
  (define (open-loopback who address take)
    (define-values (host port path) (parts-of address))
    (define closing (make-socket-cancellation))
    ;; #f when another program has the port, and none when this machine has no
    ;; such address, as some have no ::1.
    (define (listen host port)
      (guard (c [(socket-error? c)
                 (case (socket-error-errno c)
                   [(eaddrinuse) #f]
                   [(eaddrnotavail eafnosupport) 'none]
                   [else (error who (text-without-values c))])])
        (tcp-listen host port)))
    (define (port-of listener) (let-values ([(host port) (tcp-socket-address listener)]) port))
    ;; A browser can take localhost for ::1 first, where another user of this
    ;; machine could listen at the same port and be given what comes back.
    (define (listen-at port)
      (define first (listen "127.0.0.1" port))
      (define second (if (and first (string=? host "localhost")) (listen "::1" (port-of first)) 'none))
      (cond
        [(not first) (taken port)]
        [second (remq 'none (list first second))]
        [(= port 0)
         ;; Held meanwhile, or it could be given again.
         (dynamic-wind void (lambda () (listen-at 0)) (lambda () (socket-close! first)))]
        [else (socket-close! first) (taken port)]))
    (define (taken port) (error who (format "another program has port ~a, which this sign-in needs" port)))
    (define listeners (listen-at port))
    (define (serve socket)
      (let ([line (request-line socket)])
        (when line
          (let* ([words (split line #\space)] [target (if (> (length words) 1) (cadr words) "")])
            (let-values ([(asked query) (parted target #\?)])
              (cond
                [(not (string=? (car words) "GET")) (respond socket "405 Method Not Allowed" "This page can only be read.")]
                [(not (string=? asked path)) (respond socket "404 Not Found" "There is nothing here.")]
                [(take (address-fields target)) => (lambda (why) (respond socket "400 Bad Request" why))]
                [else (respond socket "200 OK" "Chai has what it needs. You can close this page.")]))))))
    (define mutex (make-mutex))
    (define open 0)
    (define (counted?) (with-mutex mutex (and (< open most-connections) (begin (set! open (+ open 1)) #t))))
    (define (report-trouble c) (when (and c (not (socket-error? c))) (report 'sign-in (text-without-values c))))
    ;; Each on a thread of its own, as browsers also open connections on which
    ;; they send nothing.
    (define (serve-apart socket)
      (if (counted?)
          (start-thread (lambda () (serve socket))
            (lambda (c)
              (socket-close! socket)
              (with-mutex mutex (set! open (- open 1)))
              (report-trouble c)))
          (socket-close! socket)))
    (define (accept-all listener)
      (define socket
        (guard (c [(and (socket-error? c) (not (eq? (socket-error-errno c) 'ecanceled))) (pause! 100) #f])
          (socket-accept listener #f closing)))
      (when socket (serve-apart socket))
      (accept-all listener))
    (for-each
      (lambda (listener)
        (start-thread (lambda () (accept-all listener)) (lambda (c) (socket-close! listener) (report-trouble c))))
      listeners)
    (values (format "http://~a:~a~a" host (port-of (car listeners)) path) (lambda () (socket-cancel! closing)))))
