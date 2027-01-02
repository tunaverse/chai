#!chezscheme
(library (chatgpt sign-in)
  (export sign-in! sign-out!)
  (import (chezscheme) (json) (net) (net tcp) (digest) (libcurl) (chatgpt accounts) (chatgpt catalog)
    (sessions conditions))

  ;;; OpenAI's "Sign in with ChatGPT" for open-source programs that run on the user's computer:
  ;;; https://developers.openai.com/siwc/token-sharing-open-source/sign-in

  (define scope "openid profile email offline_access resource.invoke chatgpt.tokens.use.direct")

  (define (%now) (time-second (current-time 'time-utc)))

  (define (%starts? text start)
    (let ([n (string-length start)]) (and (>= (string-length text) n) (string=? (substring text 0 n) start))))

  (define (%split text separator)
    (let loop ([i (- (string-length text) 1)] [end (string-length text)] [parts '()])
      (cond
        [(< i 0) (cons (substring text 0 end) parts)]
        [(char=? (string-ref text i) separator) (loop (- i 1) i (cons (substring text (+ i 1) end) parts))]
        [else (loop (- i 1) end parts)])))

  ;;; Base64 of the URL, without padding

  (define digits "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")

  (define (%encode bytes)
    (let ([n (bytevector-length bytes)])
      (let loop ([i 0] [bits 0] [held 0] [chars '()])
        (cond
          [(>= bits 6)
           (loop i (- bits 6) held
             (cons (string-ref digits (bitwise-and (bitwise-arithmetic-shift-right held (- bits 6)) 63)) chars))]
          [(< i n) (loop (+ i 1) (+ bits 8) (+ (* (bitwise-and held 63) 256) (bytevector-u8-ref bytes i)) chars)]
          [else
           (list->string
             (reverse
               (if (> bits 0)
                   (cons (string-ref digits (bitwise-and (* held (expt 2 (- 6 bits))) 63)) chars)
                   chars)))]))))

  (define (%decode text)
    (define (value c)
      (cond
        [(char<=? #\A c #\Z) (- (char->integer c) 65)]
        [(char<=? #\a c #\z) (- (char->integer c) 71)]
        [(char<=? #\0 c #\9) (+ (char->integer c) 4)]
        [(char=? c #\-) 62]
        [(char=? c #\_) 63]
        [(char=? c #\=) #f]
        [else (errorf #f "that is no base64")]))
    (let-values ([(out done) (open-bytevector-output-port)])
      (let loop ([i 0] [bits 0] [held 0])
        (when (< i (string-length text))
          (let ([v (value (string-ref text i))])
            (when v
              (let ([bits (+ bits 6)] [held (+ (* (bitwise-and held 255) 64) v)])
                (if (>= bits 8)
                    (begin
                      (put-u8 out (bitwise-and (bitwise-arithmetic-shift-right held (- bits 8)) 255))
                      (loop (+ i 1) (- bits 8) held))
                    (loop (+ i 1) bits held)))))))
      (done)))

  (define (%sha256 text) (digest sha256 (string->utf8 text)))

  (define (%random) (%encode (%sha256 (random-text 32))))

  ;;; The ID token

  (define (%field object name)
    (let ([entry (and (pair? object) (assoc name object))]) (and entry (cdr entry))))

  (define (%integer bytes)
    (let loop ([i 0] [n 0])
      (if (= i (bytevector-length bytes)) n (loop (+ i 1) (+ (* n 256) (bytevector-u8-ref bytes i))))))

  ;; RSASSA-PKCS1-v1_5 with SHA-256: the signature raised to the public exponent is this block and no other.
  (define (%signed? signed signature key)
    (let* ([modulus (%integer (%decode (%field key "n")))]
           [exponent (%integer (%decode (%field key "e")))]
           [length (div (+ (bitwise-length modulus) 7) 8)]
           [info #vu8(#x30 #x31 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65 #x03 #x04 #x02 #x01 #x05 #x00 #x04 #x20)]
           [hash (%sha256 signed)]
           [tail (+ (bytevector-length info) (bytevector-length hash))])
      (and (>= length 256)
           (>= exponent 65537)
           (= (bytevector-length signature) length)
           (< (%integer signature) modulus)
           (let ([block (make-bytevector length #xff)])
             (bytevector-u8-set! block 0 0)
             (bytevector-u8-set! block 1 1)
             (bytevector-u8-set! block (- length tail 1) 0)
             (bytevector-copy! info 0 block (- length tail) (bytevector-length info))
             (bytevector-copy! hash 0 block (- length (bytevector-length hash)) (bytevector-length hash))
             (= (expt-mod (%integer signature) exponent modulus) (%integer block))))))

  (define (%claims token client nonce)
    (define (refuse why) (errorf #f "ChatGPT's answer is not to be trusted: ~a" why))
    ;; What raises here can quote a piece of the token.
    (define (read-of thunk) (guard (c [#t (refuse "its ID token cannot be read")]) (thunk)))
    (define (decoded part) (read-of (lambda () (string->json (utf8->string (%decode part))))))
    (let ([parts (if (string? token) (%split token #\.) '())])
      (unless (= (length parts) 3) (refuse "there is no ID token"))
      (let*-values ([(header) (decoded (car parts))]
                    [(claims) (decoded (cadr parts))]
                    [(status keys) (http-call "GET" (auth-url "/.well-known/jwks.json") '() #f)])
        (unless (and (= status 200) (vector? (%field keys "keys"))) (refuse "OpenAI's keys were not given"))
        (let ([key (find (lambda (key)
                           (and (equal? (%field key "kty") "RSA") (equal? (%field key "kid") (%field header "kid"))))
                     (vector->list (%field keys "keys")))]
              [audience (%field claims "aud")])
          (unless (and (equal? (%field header "alg") "RS256") key
                       (%signed? (string-append (car parts) "." (cadr parts)) (read-of (lambda () (%decode (caddr parts))))
                         key))
            (refuse "its signature is wrong"))
          (unless (equal? (%field claims "iss") (issuer)) (refuse "another issued it"))
          (unless (if (vector? audience) (member client (vector->list audience)) (equal? audience client))
            (refuse "it is for another program"))
          (unless (let ([ends (%field claims "exp")]) (and (number? ends) (> ends (- (%now) 60))))
            (refuse "it has ended"))
          (unless (equal? (%field claims "nonce") nonce) (refuse "it is of another sign-in"))
          (unless (string? (%field claims "sub")) (refuse "it names nobody"))
          claims))))

  ;;; The answer of the browser

  (define (%percent-decoded text)
    (define (hex? c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f) (char<=? #\A c #\F)))
    (let-values ([(out done) (open-bytevector-output-port)])
      (let loop ([i 0])
        (when (< i (string-length text))
          (let* ([c (string-ref text i)]
                 [byte (and (char=? c #\%) (< (+ i 2) (string-length text))
                            (hex? (string-ref text (+ i 1))) (hex? (string-ref text (+ i 2)))
                            (string->number (substring text (+ i 1) (+ i 3)) 16))])
            (cond
              [byte (put-u8 out byte) (loop (+ i 3))]
              [else
               (put-bytevector out (string->utf8 (if (char=? c #\+) " " (string c))))
               (loop (+ i 1))]))))
      (utf8->string (done))))

  ;; An error's code is a word; anything else that is in its place is not repeated, as it may be what was pasted.
  (define (%error-word text)
    (if (for-all (lambda (c) (or (char-alphabetic? c) (memv c '(#\_ #\-)))) (string->list text)) text "no reason given"))

  ;; What the listener is asked for and what is pasted both pass here. Gives (code CODE CLIENT), (denied WHY), or
  ;; (wrong WHY) for an address that is not the answer to this sign-in, which goes on.
  (define (%answer address redirect state registered)
    (let ([start (string-append redirect "?")])
      (if (not (%starts? address start))
          (list 'wrong (format "the address of this sign-in starts with ~a" start))
          (let* ([query (map (lambda (part)
                               (let ([at (let find ([i 0])
                                           (cond [(= i (string-length part)) i]
                                                 [(char=? (string-ref part i) #\=) i]
                                                 [else (find (+ i 1))]))])
                                 (cons (%percent-decoded (substring part 0 at))
                                   (%percent-decoded
                                     (substring part (min (+ at 1) (string-length part)) (string-length part))))))
                          (%split (substring address (string-length start) (string-length address)) #\&))]
                 [of (lambda (name) (let ([e (assoc name query)]) (and e (not (string=? (cdr e) "")) (cdr e))))]
                 [client (of "client_id")])
            (cond
              [(not (equal? (of "state") state)) (list 'wrong "that address is of another sign-in")]
              [(of "error") (list 'denied (%error-word (of "error")))]
              [(not (of "code")) (list 'wrong "that address has no code")]
              [(and registered client (not (string=? client registered)))
               (list 'denied "the answer is for another registration")]
              [(not (or registered (and client (not (string=? client "dynamic_agent_client")))))
               (list 'denied "ChatGPT did not register Chai")]
              [else (list 'code (of "code") (or registered client))])))))

  (define (%page status title)
    (let ([body (string->utf8
                  (format "<!doctype html><meta charset=\"utf-8\"><title>Chai</title><p>~a</p>\n" title))])
      (values
        (string->utf8
          (format
            (string-append "HTTP/1.1 ~a\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: ~a\r\n"
              "Connection: close\r\n\r\n")
            status (bytevector-length body)))
        body)))

  ;;; The listener. Any process of this computer can connect to it, and send slowly or nothing, so no connection is
  ;;; waited for: each is read as far as it has sent.

  (define-record-type connection (fields socket until (mutable text)))

  ;; The path of the request that TEXT begins with, "" when it asks for none, or #f while its first line is not whole.
  (define (%request-path text)
    (let ([line (let find ([i 0])
                  (cond [(= i (string-length text)) #f]
                        [(char=? (string-ref text i) #\return) (substring text 0 i)]
                        [else (find (+ i 1))]))])
      (and line
           (let ([words (%split line #\space)])
             (if (and (= (length words) 3) (string=? (car words) "GET")) (cadr words) "")))))

  (define (%reply! s answer)
    (let-values ([(head body)
                  (cond
                    [(not answer) (%page "404 Not Found" "There is nothing here.")]
                    [(eq? (car answer) 'code) (%page "200 OK" "Chai has ChatGPT's answer. You may close this page.")]
                    [else (%page "400 Bad Request" "ChatGPT was not signed in to. Go back to Chai.")])])
      (socket-send s head 5)
      (socket-send s body 5)))

  ;; Reads what has come on C. Gives 'open while there is more to wait for, and else 'closed or the sign-in's answer.
  (define (%serve! c origin redirect state registered)
    (define s (connection-socket c))
    (define (closed result) (socket-close! s) result)
    (guard (e [(socket-error? e) (closed 'closed)])
      (let ([got (and (socket-wait-input s 0) (socket-receive s 4096 1))])
        (when (and got (not (eof-object? got)))
          (connection-text-set! c
            (string-append (connection-text c)
              (bytevector->string got (make-transcoder (latin-1-codec) (eol-style none))))))
        (cond
          [(%request-path (connection-text c))
           => (lambda (path)
                (let ([answer (and (%starts? path "/auth/callback?")
                                   (%answer (string-append origin path) redirect state registered))])
                  (guard (e [(socket-error? e) (void)]) (%reply! s answer))
                  (closed (if (and answer (not (eq? (car answer) 'wrong))) answer 'closed))))]
          [(or (eof-object? got) (> (string-length (connection-text c)) 16384) (> (%now) (connection-until c)))
           (closed 'closed)]
          [else 'open]))))

  ;; CONNECTIONS with those that wait on LISTENER, the newest first and 64 at most.
  (define (%accepted listener connections)
    (let loop ([connections connections] [n 0])
      (if (and (< n 16) (socket-wait-input listener 0))
          (loop
            (guard (e [(socket-error? e) connections])
              (cons (make-connection (socket-accept listener 1) (+ (%now) 10) "") connections))
            (+ n 1))
          (let trim ([connections connections] [kept 0])
            (cond
              [(null? connections) '()]
              [(< kept 64) (cons (car connections) (trim (cdr connections) (+ kept 1)))]
              [else (socket-close! (connection-socket (car connections))) (trim (cdr connections) kept)])))))

  (define (%wait listener origin redirect state registered pasted warn)
    (let ([deadline (+ (%now) 600)])
      (let loop ([connections '()])
        (when (> (%now) deadline) (errorf #f "nothing came from the browser in ten minutes"))
        (let serve ([rest (%accepted listener connections)] [open '()])
          (if (pair? rest)
              (let ([result (%serve! (car rest) origin redirect state registered)])
                (case result
                  [(open) (serve (cdr rest) (cons (car rest) open))]
                  [(closed) (serve (cdr rest) open)]
                  [else result]))
              (let ([line (guard (e [#t (for-each (lambda (c) (socket-close! (connection-socket c))) open) (raise e)])
                            (pasted))])
                (if line
                    (let ([answer (%answer line redirect state registered)])
                      (cond
                        [(eq? (car answer) 'wrong) (warn (cadr answer)) (loop (reverse open))]
                        [else answer]))
                    (loop (reverse open)))))))))

  ;;; Signing in and out

  (define (%token-request fields)
    (http-call "POST" (auth-url "/api/accounts/oauth/token")
      '(("content-type" . "application/x-www-form-urlencoded")) (form-body fields)))

  ;; The sign-in that listens on LISTENER, for the registration that ACCOUNT, or #f, has.
  (define (%attempt name account host listener show pasted warn keep)
    (let*-values ([(address port) (tcp-socket-address listener)]
                  [(origin) (format "http://127.0.0.1:~a" port)]
                  [(redirect) (string-append origin "/auth/callback")]
                  [(state) (%random)]
                  [(nonce) (%random)]
                  [(verifier) (%random)])
      (define registered (account-field account "client_id"))
      (define email (account-field account "email"))
      (define id-token (account-field account "id_token"))
      (define (authorize hint)
        (string-append (auth-url "/api/accounts/authorize") "?"
          (form-body
            `(("client_id" . ,(or registered "dynamic_agent_client"))
              ,@(cond
                  [(not registered) '(("agent_name_hint" . "Chai"))]
                  [else `(,@hint ,@(if email `(("login_hint" . ,email)) '()))])
              ("ext_agent_host_id" . ,host) ("response_type" . "code") ("redirect_uri" . ,redirect) ("scope" . ,scope)
              ("resource" . ,resource) ("state" . ,state) ("nonce" . ,nonce) ("code_challenge_method" . "S256")
              ("code_challenge" . ,(%encode (%sha256 verifier)))))))
      (show (authorize '()) redirect (authorize (if id-token `(("id_token_hint" . ,id-token)) '())))
      (let ([answer (%wait listener origin redirect state registered pasted warn)])
        (when (eq? (car answer) 'denied) (errorf #f "ChatGPT was not signed in to: ~a" (cadr answer)))
        (%exchange name (cadr answer) (caddr answer) redirect verifier nonce keep))))

  (define (sign-in! name show pasted warn keep)
    "Signs in to ChatGPT as the account NAME, and gives two values: the email address and the models. (SHOW ADDRESS
REDIRECT HINTED) is to get the user to the address ADDRESS, from which his browser comes back to REDIRECT; HINTED is the
same address with the account's ID token, which is for a browser to open and for nothing that keeps or prints it.
(PASTED) is called over and over: it waits a moment, as its caller's program waits, and gives a line that the user pasted
when his browser cannot come back, or #f; it raises when the sign-in is to end. (WARN WHY) says why a line was not taken.
(KEEP THUNK) calls THUNK, which saves the account, unless the sign-in is to end, when it raises. Returns when the sign-in
is done."
    (let* ([host (host-id)]
           [account (with-accounts (lambda () (read-account name)))]
           [listener (tcp-listen "127.0.0.1" 0)])
      ;; Not a dynamic-wind, whose after thunk would run at every pause of the caller's.
      (call-with-values
        (lambda ()
          (guard (c [#t (socket-close! listener) (raise c)])
            (%attempt name account host listener show pasted warn keep)))
        (lambda (email models)
          (socket-close! listener)
          (values email models)))))

  (define (%exchange name code client redirect verifier nonce keep)
    (let-values ([(status body)
                  (%token-request
                    `(("grant_type" . "authorization_code") ("client_id" . ,client) ("code" . ,code)
                      ("code_verifier" . ,verifier) ("redirect_uri" . ,redirect) ("resource" . ,resource)))])
      (unless (and (= status 200) (string? (%field body "access_token")) (string? (%field body "refresh_token")))
        (errorf #f "OpenAI did not give a sign-in: status ~a" status))
      (unless (member "chatgpt.tokens.use.direct" (%split (or (%field body "scope") "") #\space))
        (errorf #f "you are signed in, but did not allow Chai to use your ChatGPT plan; sign in again and allow it"))
      (let* ([claims (%claims (%field body "id_token") client nonce)]
             [subject (%field claims "sub")]
             [email (%field claims "email")]
             [token (%field body "access_token")])
        (with-accounts
          (lambda ()
            (keep
              (lambda ()
                (let ([known (account-field (read-account name) "subject")])
                  (when (and known (not (equal? known subject)))
                    (errorf #f "~a is the name of another ChatGPT account; sign in to this one under another name" name)))
                (save-account! name
                  `(("client_id" . ,client) ("subject" . ,subject) ,@(if (string? email) `(("email" . ,email)) '())
                    ,@(if (stand-in) `(("stand-in" . ,(stand-in))) '())
                    ("id_token" . ,(%field body "id_token"))
                    ("access_token" . ,token)
                    ("refresh_token" . ,(%field body "refresh_token"))
                    ("expires" . ,(+ (%now) (or (%field body "expires_in") 3600)))))))))
        (values email
          (guard (c [#t (fprintf (current-error-port) "chai: the models were not given: ~a\n" (condition-text c))
                        '()])
            (fetch-models! name token))))))

  ;; Gives whether OpenAI took the token back, after the tries that a fault of the network or of OpenAI is worth.
  (define (%revoked? account)
    (let try ([tries 1])
      (let ([status (guard (c [(http-error? c) #f])
                      (let-values ([(status body)
                                    (http-call "POST" (auth-url "/api/accounts/oauth/revoke")
                                      '(("content-type" . "application/x-www-form-urlencoded"))
                                      (form-body
                                        `(("token" . ,(account-field account "refresh_token"))
                                          ("token_type_hint" . "refresh_token")
                                          ("client_id" . ,(account-field account "client_id")))))])
                        status))])
        (cond
          [(eqv? status 200) #t]
          [(and (< tries 3) (or (not status) (>= status 500)))
           (sleep (make-time 'time-duration 0 tries))
           (try (+ tries 1))]
          [else #f]))))

  (define (sign-out! name)
    "Forgets the tokens of the account NAME, its ID token too. Gives 'absent when it was not signed in, and else whether
OpenAI confirmed that the sign-in has ended."
    (with-accounts
      (lambda ()
        (let ([account (read-account name)])
          (if (signed-in? account)
              (let ([confirmed? (%revoked? account)])
                (forget-tokens! name)
                (forget! name '("id_token"))
                confirmed?)
              (begin
                ;; The sign-in had ended, and this is the user's word that he is done with it.
                (forget! name '("id_token"))
                'absent)))))))
