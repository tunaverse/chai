(library (web http)
  (export get-page)
  (import (chezscheme) (libcurl) (url) (web address))

  (define %most-redirects 10)

  (define (stripped host)
    (if (char=? (string-ref host 0) #\[) (substring host 1 (- (string-length host) 1)) host))

  ;; (url . headers) for each way to ask for U. An address is checked before it is asked, and curl looks a name up
  ;; again, which may give another address by then. Over https that one has no certificate for the name, so nothing is
  ;; sent to it; over http the checked address itself is asked, and told the name.
  (define (targets u open?)
    (let* ([scheme (url-scheme u)] [host (host->string (url-host u))]
           [port (or (url-port u) (if (string=? scheme "https") 443 80))])
      (cond
        [(open? host port) (list (list (url->string u)))]
        [else
         (let ([found (addresses (stripped host) port)])
           (when (exists (lambda (a) (local-address? (cdr a))) found)
             (errorf #f
               "~a is an address of this computer or its network; the user has not opened it with the option web:local"
               host))
           (if (string=? scheme "https")
               (list (list (url->string u)))
               (map (lambda (a)
                      (let ([address (if (= (bytevector-length (cdr a)) 4) (car a) (string-append "[" (car a) "]"))])
                        (list (format "http://~a:~a~a~a" address port (url-path u)
                                (if (url-query u) (string-append "?" (url-query u)) ""))
                              (cons "Host" (if (url-port u) (format "~a:~a" host port) host)))))
                 found)))])))

  (define (parsed text base)
    (let ([u (string->url text base)])
      (unless (and u (member (url-scheme u) '("http" "https")) (url-host u))
        (errorf #f "~a is not an address that begins with http:// or https://" text))
      (unless (and (string=? (url-username u) "") (string=? (url-password u) ""))
        (errorf #f "an address with a user name or a password in it is not asked for"))
      u))

  (define (body port most)
    (let-values ([(out made) (open-bytevector-output-port)])
      (let loop ([size 0])
        (let ([piece (get-bytevector-some port)])
          (cond
            [(eof-object? piece) (values (made) #f)]
            [(> (+ size (bytevector-length piece)) most)
             (put-bytevector out piece 0 (- most size))
             (values (made) #t)]
            [else
             (put-bytevector out piece)
             (loop (+ size (bytevector-length piece)))])))))

  ;; Asks for the address TEXT and follows redirects. Each address on the way has to be public, or one that OPEN?,
  ;; called with a host and a port, allows. Gives the address that answered, its status, the type it gave or #f, at most
  ;; MOST bytes of what it sent, and whether that was cut.
  (define (get-page client text open? canceller most)
    (define (ask ways options)
      (define answered? #f)
      (guard (c [(and (http-error? c) (not (http-cancelled? c)) (not answered?) (pair? (cdr ways)))
                 (ask (cdr ways) options)])
        (call-with-http-response client "GET" (caar ways)
          (cons* '("User-Agent" . "Chai (+https://github.com/tunaverse/chai)")
                 '("Accept" . "text/html,text/markdown,text/plain,application/xhtml+xml,application/pdf,*/*;q=0.5")
                 (cdar ways))
          #f options
          (lambda (head port)
            (set! answered? #t)
            (let ([status (http-response-status head)] [location (http-response-header head "location")])
              (if (and location (memv status '(301 302 303 307 308)))
                  (values status location #f #f)
                  (let-values ([(bytes cut?) (body port most)])
                    (values status (http-response-header head "content-type") bytes cut?))))))))
    ;; A proxy would look names up itself, where nothing can check them.
    (let ([options (http-options [max-redirects 0] [no-proxy "*"] [connect-timeout 15000] [timeout 120000]
                     [idle-timeout 30000] [canceller canceller])])
      (let hop ([u (parsed text #f)] [redirects 0])
        (let-values ([(status said bytes cut?) (ask (targets u open?) options)])
          (cond
            [bytes (values (url->string u) status said bytes cut?)]
            [(= redirects %most-redirects) (errorf #f "~a redirects more than ~a times" text %most-redirects)]
            [else (hop (parsed said u) (+ redirects 1))]))))))
