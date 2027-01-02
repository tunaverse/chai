#!chezscheme
(library (chatgpt accounts)
  (export account-name? account-names read-account signed-in? account-field save-account! forget! forget-tokens! with-accounts
    access-token host-id random-text stand-in issuer api-url auth-url resource http-call form-body write-private!)
  (import (chezscheme) (json) (libcurl) (sessions places) (sessions conditions))

  (define resource "https://api.openai.com/v1")

  ;; Loopback only: anything else that sets the variable would be given the user's tokens.
  (define (stand-in)
    (let ([url (getenv "CHAI_CHATGPT_STAND_IN")] [start "http://127.0.0.1:"])
      (and url
           (> (string-length url) (string-length start))
           (string=? (substring url 0 (string-length start)) start)
           (for-all char-numeric? (string->list (substring url (string-length start) (string-length url))))
           url)))

  (define (issuer) (or (stand-in) "https://auth.openai.com"))
  (define (auth-url path) (string-append (issuer) path))
  (define (api-url) (if (stand-in) (string-append (stand-in) "/v1") resource))

  (define (folder) (string-append (data-folder) "/chatgpt"))
  (define (file name) (string-append (folder) "/" name))

  (define (account-name? name)
    "Whether NAME can name an account: small letters, digits, - and _, not beginning with - or _."
    (and (string? name) (< 0 (string-length name) 41)
         (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\0 c #\9) (memv c '(#\- #\_)))) (string->list name))
         (not (memv (string-ref name 0) '(#\- #\_)))))

  (define (account-names)
    "The accounts that were ever signed in to, in order."
    (if (file-directory? (folder))
        (sort string<?
          (filter account-name?
            (map path-root
              (filter (lambda (name) (and (string=? (path-extension name) "json") (account-name? (path-root name))))
                (directory-list (folder))))))
        '()))

  ;; What is no object holds no field: an error about it would quote it, and it can hold a token.
  (define (account-field account name)
    (let ([entry (and (pair? account) (for-all pair? account) (assoc name account))]) (and entry (cdr entry))))

  (define (read-account name)
    "What is saved of the account NAME, or #f."
    (let ([path (file (string-append name ".json"))])
      (and (file-exists? path)
           (guard (c [(json-error? c) (errorf #f "~a is damaged; remove it and run: chai login chatgpt ~a" path name)])
             (string->json (call-with-input-file path get-string-all))))))

  ;; A token goes only to where it is from: with the stand-in for the tests, only one that it gave.
  (define (signed-in? account)
    (and (account-field account "refresh_token") (equal? (account-field account "stand-in") (stand-in))))

  ;; One step, so that no reader finds half a sign-in, and no other user ever a readable one.
  (define (write-private! path text)
    (let ([temporary (string-append path ".new")])
      (when (file-exists? temporary) (delete-file temporary))
      (let ([port (open-file-output-port temporary (file-options) (buffer-mode block) (native-transcoder))])
        (dynamic-wind
          void
          (lambda ()
            (chmod temporary #o600)
            (put-string port text)
            (flush-output-port port))
          (lambda () (close-port port))))
      (sync! temporary)
      (rename-file temporary path)
      (sync! (folder))))

  (define (save-account! name account)
    (write-private! (file (string-append name ".json")) (json->string account)))

  (define (forget! name fields)
    "Removes the FIELDS of what is saved of the account NAME."
    (let ([account (read-account name)])
      (when account
        (save-account! name (remp (lambda (field) (member (car field) fields)) account)))))

  ;; The ID token stays, so that a sign-in after this one ended by itself can be hinted with it; a sign-out drops it.
  (define (forget-tokens! name)
    "Forgets the tokens that the account NAME asks and renews with."
    (forget! name '("access_token" "refresh_token" "expires")))

  ;; A token that renews is replaced by the renewal, so two renewals of one token, by two threads or by Chai and a
  ;; command, would end the sign-in. The lock is unlocked before it is closed, as a process that was started meanwhile
  ;; can hold the file open.
  (define (with-accounts thunk)
    "Calls THUNK while no other thread or process changes the accounts."
    (make-folders! (folder))
    (chmod (folder) #o700)
    (let ([port (open-file-output-port (file "lock") (file-options no-fail no-truncate))])
      (dynamic-wind
        (lambda ()
          (unless (= 0 (flock! (port-file-descriptor port) 2)) (errorf #f "~a cannot be locked" (file "lock"))))
        thunk
        (lambda () (flock! (port-file-descriptor port) 8) (close-port port)))))

  (define (random-text bytes)
    "BYTES random bytes, in hexadecimal."
    (let ([random (call-with-port (open-file-input-port "/dev/urandom") (lambda (in) (get-bytevector-n in bytes)))])
      (apply string-append
        (map (lambda (byte) (string-downcase (format "~2,'0x" byte))) (bytevector->u8-list random)))))

  ;; A UUID of version 4, which names this computer to OpenAI and nothing else.
  (define (host-id)
    (with-accounts
      (lambda ()
        (let ([path (file "host")])
          (if (file-exists? path)
              (call-with-input-file path get-line)
              (let* ([x (random-text 16)]
                     [id (format "urn:uuid:~a-~a-4~a-8~a-~a" (substring x 0 8) (substring x 8 12) (substring x 13 16)
                           (substring x 17 20) (substring x 20 32))])
                (write-private! path id)
                id))))))

  ;;; Requests

  ;; FIELDS, pairs of texts, as a query or a form holds them.
  (define (form-body fields)
    (define (encoded text)
      (apply string-append
        (map (lambda (byte)
               (let ([c (integer->char byte)])
                 (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\. #\_ #\~)))
                     (string c)
                     (format "%~2,'0X" byte))))
          (bytevector->u8-list (string->utf8 text)))))
    (let loop ([fields fields] [text ""])
      (if (null? fields)
          text
          (loop (cdr fields)
            (string-append text (if (string=? text "") "" "&") (encoded (caar fields)) "=" (encoded (cdar fields)))))))

  (define client
    (let ([mutex (make-mutex)] [client #f])
      (lambda ()
        (with-mutex mutex
          (unless client (set! client (make-http-client)))
          client))))

  (define (http-call method url headers body)
    "Sends a request, and gives two values: the status, and the JSON of the answer or #f. Raises with no answer."
    (let* ([response (http-request (client) method url (cons '("user-agent" . "chai") headers)
                       (and body (string->utf8 body))
                       (http-options [timeout 60000] [max-redirects 0] [no-proxy (and (stand-in) "*")]))]
           [bytes (http-response-body response)])
      (values (http-response-status response)
        (guard (c [(json-error? c) #f]) (and (> (bytevector-length bytes) 0) (string->json (utf8->string bytes)))))))

  ;;; The token

  ;; Seconds before a token ends from which on it is renewed.
  (define margin 300)

  (define (%now) (time-second (current-time 'time-utc)))

  ;; Only the code of an error is told: the rest of an answer is not looked at, so that no token gets into a message.
  (define (%error-code body)
    (define (field object name)
      (let ([entry (and (pair? object) (for-all pair? object) (assoc name object))]) (and entry (cdr entry))))
    (let* ([error (field body "error")] [code (if (string? error) error (field error "code"))])
      (if (and (string? code) (for-all (lambda (c) (or (char-alphabetic? c) (memv c '(#\_ #\-)))) (string->list code)))
          code
          "no reason given")))

  (define %ended
    '("invalid_grant" "invalid_refresh_token" "token_expired" "refresh_token_expired" "refresh_token_invalidated"
      "refresh_token_reused"))

  ;; Two values: a token of the account NAME, and the milliseconds until it is to be asked for again. LAST is what this
  ;; gave before, or #f: asked again before the token is due, it was refused, and is renewed. Raises when the sign-in
  ;; has ended.
  (define (access-token name last)
    ;; chez-ai shows the message of such a condition and none of its irritants.
    (define (again why)
      (raise
        (condition (make-signed-out "chatgpt" name)
          (make-message-condition
            (format "~a. Sign in to it again; in a terminal: chai login chatgpt ~a" why name)))))
    (with-accounts
      (lambda ()
        (let ([account (read-account name)])
          (unless (signed-in? account) (again (format "the ChatGPT account ~a is not signed in" name)))
          (let* ([token (account-field account "access_token")]
                 [expires (account-field account "expires")]
                 [due? (>= (%now) (- expires margin))])
            (define (lasting token expires) (values token (* 1000 (max 1 (- expires margin (%now))))))
            (define (not-renewed why)
              ;; One that was not refused still serves until it ends.
              (if (and due? (< (%now) expires))
                  (values token 30000)
                  (error #f (format "the sign-in of the ChatGPT account ~a could not be renewed: ~a" name why))))
            (if (and (not due?) (not (equal? token last)))
                (lasting token expires)
                (let-values ([(status body)
                              (guard (c [(http-error? c) (values #f (condition-message c))])
                                (http-call "POST" (auth-url "/api/accounts/oauth/token")
                                  '(("content-type" . "application/x-www-form-urlencoded"))
                                  (form-body
                                    `(("grant_type" . "refresh_token")
                                      ("client_id" . ,(account-field account "client_id"))
                                      ("refresh_token" . ,(account-field account "refresh_token"))
                                      ("resource" . ,resource)))))])
                  (cond
                    [(not status) (not-renewed body)]
                    [(and (= status 200) (account-field body "access_token") (account-field body "refresh_token"))
                     (let ([token (account-field body "access_token")]
                           [expires (+ (%now) (or (account-field body "expires_in") 3600))])
                       (save-account! name
                         (append
                           `(("access_token" . ,token) ("refresh_token" . ,(account-field body "refresh_token"))
                             ("expires" . ,expires))
                           (remp (lambda (field) (member (car field) '("access_token" "refresh_token" "expires")))
                             account)))
                       (lasting token expires))]
                    [(member (%error-code body) %ended)
                     (forget-tokens! name)
                     (again (format "the sign-in of the ChatGPT account ~a has ended" name))]
                    [else (not-renewed (format "status ~a, ~a" status (%error-code body)))])))))))))
