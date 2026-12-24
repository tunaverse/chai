(library (chai engine sign-ins)
  (export make-sign-in run-sign-in! give-to-sign-in! stop-sign-in! accounts-status sign-out!
    sign-in-account sign-in-show! sign-in-page! sign-in-answer sign-in-pause! sign-in-state sign-in-verifier sign-in-challenge)
  (import (chezscheme) (digest) (chai engine json) (chai engine errors) (chai engine system) (chai engine apart)
    (chai engine settings) (chai engine registry) (chai engine core) (chai engine loopback))

  (define-record-type sign-in (nongenerative) (sealed #t)
    (fields account     ; the name that the user gave it, or #f
            state       ; goes to the vendor and comes back, so that no other page can answer
            verifier    ; shows the vendor that who has the code also asked for it
            tell        ; tells the client: a kind, and its fields
            mutex changed
            (mutable pasted?)        ; whether the user may give something back
            (mutable answer-given)   ; the fields that came back, or #f
            (mutable over?)
            (mutable closers))       ; what closes its pages
    (protocol
      (lambda (new)
        (lambda (account tell)
          (new account (random-hex 32) (random-hex 32) tell (make-mutex) (make-condition) #f #f #f '())))))

  (define-syntax with-sign-in
    (syntax-rules () [(_ s body ...) (undisturbed (with-mutex (sign-in-mutex s) body ...))]))

  (define (check who what valid? value)
    (unless valid? (assertion-violationf who "~s is not ~a" value what)))
  (define (check-sign-in who s) (check who "a sign-in" (sign-in? s) s))

  ;;; ---------------------------------------------------------------- for clients

  ;; REGISTERED is what find-account gives. TELL is called with shown and the
  ;; fields address and code, whenever there is something to show, and once at
  ;; the end with ended and account or problem.
  (define (run-sign-in! engine registered s)
    (define (stopped?) (or (sign-in-over? s) (not (eq? (engine-stage engine) 'running))))
    (define (ended problem account)
      ((sign-in-tell s) 'ended (object (optional "account" account) (optional "problem" problem))))
    (start-thread
      (lambda ()
        (let* ([result (run-hook engine (account-sign-in registered) stopped? s)] [stopped? (sign-in-over? s)])
          (stop-sign-in! s)
          (case (ending-how result)
            [(returned) (ended #f (and (string? (ending-value result)) (ending-value result)))]
            [(raised) (ended (if stopped? "it was stopped" (text-without-values (ending-value result))) #f)]
            [else (ended (if stopped? "it was stopped" "it took too long") #f)])))
      (lambda (c) (when c (stop-sign-in! s) (ended (text-without-values c) #f)))))

  (define (stop-sign-in! s)
    (let ([closers
           (with-sign-in s
             (let ([closers (sign-in-closers s)])
               (sign-in-over?-set! s #t)
               (sign-in-closers-set! s '())
               (condition-broadcast (sign-in-changed s))
               closers))])
      (for-each (lambda (close!) (close!)) closers)))

  (define (take-fields! s fields)
    (define (get name) (json-ref fields name))
    (cond
      [(not (equal? (get "state") (sign-in-state s))) "This does not belong to the sign-in that goes on."]
      [(not (or (get "code") (get "error"))) "This has no code."]
      [else (take! s fields) #f]))
  ;; A page that is loaded again changes nothing.
  (define (take! s fields)
    (with-sign-in s
      (unless (sign-in-answer-given s)
        (sign-in-answer-given-set! s fields)
        (condition-broadcast (sign-in-changed s)))))

  (define (trimmed text)
    (define (left chars) (if (and (pair? chars) (char-whitespace? (car chars))) (left (cdr chars)) chars))
    (list->string (reverse (left (reverse (left (string->list text)))))))
  (define (address? text)
    (exists (lambda (prefix) (let ([n (string-length prefix)]) (and (> (string-length text) n) (string=? (substring text 0 n) prefix))))
      '("http://" "https://")))

  ;; TEXT is a code, or the address of the page where the user ended. Gives why
  ;; it is not wanted, or #f.
  (define (give-to-sign-in! s text)
    (define given (trimmed text))
    (cond
      [(not (with-sign-in s (sign-in-pasted? s))) "This sign-in wants nothing back."]
      [(string=? given "") "This is empty."]
      [(address? given) (take-fields! s (address-fields given))]
      [else (take! s (field "code" given)) #f]))

  (define (account-problem accounts)
    (define (account? a)
      (and (pair? a) (string? (json-ref a "name"))
           (for-all (lambda (f) (and (pair? f) (member (car f) '("name" "description" "problem")) (or (not (json-ref (cdr f))) (string? (cdr f))))) a)))
    (and (not (for-all account? accounts)) "its plugin does not name them well"))

  ;; Two values: the accounts of what is registered, each with name,
  ;; description and problem; and why they are not known, or #f.
  (define (accounts-of engine registered)
    (define result (run-hook engine (account-list registered) (lambda () #f)))
    (define (whole a) (if (string? a) (field "name" a) a))
    (case (ending-how result)
      [(returned)
       (let* ([given (ending-value result)] [accounts (if (list? given) (map (lambda (a) (whole (json-value a))) given) '(#f))]
              [problem (account-problem accounts)])
         (values (if problem '() (map (lambda (a) (remp (lambda (f) (not (json-ref (cdr f)))) a)) accounts)) problem))]
      [(raised) (values '() (text-without-values (ending-value result)))]
      [else (values '() "its plugin does not answer")]))

  (define (accounts-status engine registry)
    (map (lambda (entry)
           (let-values ([(accounts problem) (accounts-of engine (cdr entry))])
             (object (field "name" (car entry)) (field "accounts" (list->vector accounts)) (optional "problem" problem))))
         (registered-accounts registry)))

  ;; ACCOUNT can be #f where there is only one. Gives its name.
  (define (sign-out! engine registry name account)
    (define found (find-account registry name))
    (unless found (refuse 'refused (format "nothing named ~a can be signed in to" name)))
    (let-values ([(accounts problem) (accounts-of engine found)])
      (define names (map (lambda (a) (json-ref a "name")) accounts))
      (define chosen (or account (and (= (length names) 1) (car names))))
      (when problem (refuse 'refused problem))
      (cond
        [(null? names) (refuse 'refused (format "nobody is signed in to ~a" name))]
        [(not chosen) (refuse 'refused (format "say which account of ~a: ~{~a~^, ~}" name names))]
        [(not (member chosen names)) (refuse 'refused (format "~a has no account ~a" name chosen))])
      (let ([result (run-hook engine (account-sign-out found) (lambda () #f) chosen)])
        (case (ending-how result)
          [(returned) chosen]
          [(raised) (refuse 'refused (text-without-values (ending-value result)))]
          [else (refuse 'refused "it took too long")]))))

  ;;; ---------------------------------------------------------------- for plugins

  ;; Some vendors' own servers name the address, so it is as little to be
  ;; trusted as they are: a client may give it to a browser, or to a shell.
  (define (address-to-show? x)
    (and (string? x) (or (loopback-address? x) (and (address? x) (char=? (string-ref x 4) #\s)))
         (for-all (lambda (c) (and (char<=? #\! c #\~) (not (memv c '(#\" #\' #\` #\< #\> #\\ #\^ #\{ #\| #\}))))) (string->list x))))

  ;; Has the client show ADDRESS, for its user to open. With a CODE he is to
  ;; type that there, and gives nothing back; without one he can give what he
  ;; has got there.
  (define sign-in-show!
    (case-lambda
      [(s address) (sign-in-show! s address #f)]
      [(s address code)
       (define who 'sign-in-show!)
       (check-sign-in who s)
       (check who "an https address, or an http one of this machine" (address-to-show? address) address)
       (check who "a string" (or (not code) (string? code)) code)
       (with-sign-in s (sign-in-pasted?-set! s (not code)))
       ((sign-in-tell s) 'shown (object (field "address" address) (optional "code" code)))]))

  ;; Answers at ADDRESS on this machine, where the vendor sends the browser, and
  ;; gives it with the port that it has.
  (define (sign-in-page! s address)
    (define who 'sign-in-page!)
    (check-sign-in who s)
    (check who "an http address of 127.0.0.1 or localhost" (and (string? address) (loopback-address? address)) address)
    ;; Given up in between, it would keep the port until Chai ends.
    (undisturbed
      (let-values ([(whole close!) (open-loopback who address (lambda (fields) (take-fields! s fields)))])
        (unless (with-sign-in s
                  (and (not (sign-in-over? s)) (begin (sign-in-closers-set! s (cons close! (sign-in-closers s))) #t)))
          (close!)
          (stopped))
        whole)))

  (define (stopped) (error 'sign-in "it was stopped"))

  ;; Waits until READY, and raises when nobody wants the sign-in any more.
  (define (wait-for s deadline ready)
    (with-mutex (sign-in-mutex s)
      (let loop ()
        (cond
          [(sign-in-over? s) (stopped)]
          [(ready) => values]
          [(not deadline) (condition-wait (sign-in-changed s) (sign-in-mutex s)) (loop)]
          [(condition-wait (sign-in-changed s) (sign-in-mutex s) deadline) (loop)]
          [else #f]))))

  ;; Waits for what comes back to the page, or from the user, and gives its
  ;; fields, each a name and a text: code among them.
  (define (sign-in-answer s)
    (check-sign-in 'sign-in-answer s)
    (let ([fields (wait-for s #f (lambda () (sign-in-answer-given s)))])
      (when (json-ref fields "error")
        (error 'sign-in-answer
          (string-append "it was refused: " (or (json-ref fields "error_description") (json-ref fields "error")))))
      fields))

  ;; For whoever asks the vendor again and again: a plain sleep would go on
  ;; though nobody waits any more.
  (define (sign-in-pause! s ms)
    (check-sign-in 'sign-in-pause! s)
    (check 'sign-in-pause! "a number of milliseconds" (and (real? ms) (>= ms 0)) ms)
    (wait-for s (deadline-after ms) (lambda () #f))
    (void))

  ;; The code challenge of RFC 7636, method S256: base64url without padding of
  ;; the 32 bytes, which are 43 digits of 6 bits once two bits are added.
  (define (sign-in-challenge s)
    (define digits "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")
    (check-sign-in 'sign-in-challenge s)
    (let loop ([n (* 4 (bytevector-uint-ref (digest sha256 (string->utf8 (sign-in-verifier s))) 0 'big 32))] [i 43] [found '()])
      (if (= i 0)
          (list->string found)
          (loop (bitwise-arithmetic-shift-right n 6) (- i 1) (cons (string-ref digits (bitwise-and n 63)) found))))))
