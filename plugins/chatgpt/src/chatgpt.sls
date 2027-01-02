#!chai
(plugin chatgpt)
(import (chai) (sessions) (sessions conditions) (models) (options) (tables) (chatgpt accounts) (chatgpt catalog)
  (chatgpt sign-in)
  (only (ai) make-provider prepared renewed-credential)
  (only (ai provider) format-provider provider-answer)
  (only (ai vendor) make-vendor)
  (only (ai responses) responses-format)
  (only (ai request) make-request request-model request-messages request-options request-session)
  (only (ai conversation) reply-parts reply-failure reply-with-failure make-failure failure-kind failure-message
    failure-status failure-retryable? failure-retry-after))

;;; The models of a ChatGPT plan, asked through OpenAI's public Responses API with the token that a sign-in got, by a
;;; client or `chai login chatgpt`. chatgpt/MODEL@NAME asks with the account NAME. A session is given that name, and the
;;; person it stands for, when the model is chosen, or at its first request with a model that names none, and only the
;;; user changes either.

(options:define-option account "default" account-name?
  "The account for chatgpt/MODEL, when a session chooses it; chatgpt/MODEL@NAME chooses another.")

;; "gpt" of "chatgpt/gpt", or #f for another vendor's model.
(define (%ours name)
  (and name (> (string-length name) 8) (string=? (substring name 0 8) "chatgpt/")
       (substring name 8 (string-length name))))

;; Two values: the model's id and the account, or #f when ID names none.
(define (%parts id)
  (let find ([i (- (string-length id) 1)])
    (cond
      [(< i 0) (values id #f)]
      [(char=? (string-ref id i) #\@) (values (substring id 0 i) (substring id (+ i 1) (string-length id)))]
      [else (find (- i 1))])))

;; Who only ever signed in to one account needs no option.
(define (%default-account)
  (let ([names (account-names)])
    (if (and (not (member (account) names)) (= (length names) 1)) (car names) (account))))

(define (%split id)
  (let-values ([(model name) (%parts id)])
    (values model (or name (%default-account)))))

(define (%unsettled? name)
  (let ([id (%ours name)])
    (and id (let-values ([(model account) (%parts id)]) (not account)))))

(define (%sign-in-of name)
  (let ([found (and (account-name? name) (read-account name))])
    (unless (signed-in? found)
      (models:raise-signed-out "chatgpt" name
        (format "there is no sign-in for the ChatGPT account ~a. Sign in to it; in a terminal: chai login chatgpt ~a"
          name name)))
    found))

;;; The person behind a session's account, kept in the session as notes, of which an `id` sent again adds no second.

(define (%bind! session key name subject)
  (sessions:note! session key 'chatgpt `(("account" . ,name) ("subject" . ,subject))))

(define (%new-key) (string-append "chatgpt:" (random-text 8)))

(define (%field record name)
  (let ([entry (assoc name (vector-ref record 4))]) (and entry (cdr entry))))

;; The subject that the account NAME stood for when last chosen in the session of RECORDS, or #f.
(define (%noted records name)
  (fold-left
    (lambda (found r)
      (let ([data (and (string=? (vector-ref r 1) "note") (equal? (%field r "plugin") "chatgpt") (%field r "data"))])
        (if (and data (equal? (cdr (assoc "account" data)) name)) (cdr (assoc "subject" data)) found)))
    #f records))

;; A copy of a session, and an agent of one, has the session's where it has none of its own.
(define (%inherited records name)
  (let* ([from (and (pair? records) (or (%field (car records) "copy-of") (%field (car records) "parent")))]
         [theirs (if from (sessions:records from 0) '())])
    (or (%noted theirs name) (and (pair? theirs) (%inherited theirs name)))))

;; The model that the session of RECORDS has saved, or #f.
(define (%saved records)
  (fold-left
    (lambda (model r)
      (let ([chosen (and (member (vector-ref r 1) '("created" "setting")) (%field r "model"))])
        (cond [(not chosen) model] [(string=? chosen "") #f] [else chosen])))
    #f records))

;; Raises when the account NAME stands for another person than in the session, which then asks nobody. A session whose
;; model names no account is given it here.
(define (%settle! session model name subject)
  (let* ([records (sessions:records session 0)]
         [noted (%noted records name)]
         [bound (or noted (%inherited records name))]
         [saved (%saved records)])
    (when (and bound (not (string=? bound subject)))
      (errorf #f "~a is now the name of another ChatGPT account than this session was with; choose chatgpt/~a@~a \
                  again to send the session to it" name model name))
    (cond
      [(or (not saved) (%unsettled? saved))
       (sessions:choose! session (%new-key) (string-append "chatgpt/" model "@" name) #f)]
      [(not noted) (%bind! session (%new-key) name subject)])))

;; The route refuses tools beside the conversation, and a limit on the reply's length.
(define (%shaped headers body)
  (let ([tools (assoc "tools" body)])
    (values headers
      (map (lambda (field)
             (if (and tools (string=? (car field) "input"))
                 (cons "input"
                   (vector-append
                     (vector `(("type" . "additional_tools") ("role" . "developer") ("tools" . ,(cdr tools))))
                     (cdr field)))
                 field))
        (remp (lambda (field) (member (car field) '("tools" "max_output_tokens"))) body)))))

;; The token goes with one request: asked for another when the token is refused, it gives the same, so that chez-ai
;; repeats nothing by itself, which a refusal for who the user is must not be. The account of a reply's origin holds the
;; person, so that nothing one signed goes to another under the same name.
(define (%ask name subject token model request)
  (let ([provider
          (prepared
            (format-provider 'chatgpt
              (make-vendor "chatgpt" responses-format (api-url)
                '((shares-reasoning . #t) (unknown-inputs text image pdf) (encrypted-reasoning-only . #t)
                  (headers ("user-agent" . "chai"))))
              (renewed-credential (lambda () (values token #f)) (string-append name ":" subject)))
            %shaped)])
    ((provider-answer provider) (make-request model (request-messages request) (request-options request)))))

(define %mutex (make-mutex))
(define %tried (make-hashtable string-hash string=?))

;; In a task of its own, so that no request waits for it, and at most once an hour when it fails.
(define (%refresh-catalog! name)
  (let ([now (time-second (current-time 'time-monotonic))])
    (when (with-mutex %mutex
            (let ([last (hashtable-ref %tried name #f)])
              (and (catalog-due? name)
                   (or (not last) (> (- now last) 3600))
                   (begin (hashtable-set! %tried name now) #t))))
      (fork-task
        (lambda (restore)
          (guard (c [#t (report-warning 'chatgpt "the models of the account ~a were not given: ~a" name (condition-text c))])
            (let-values ([(token lasts) (access-token name #f)])
              (fetch-models! name token))))))))

(define (%named name reply)
  (let ([failure (reply-failure reply)])
    (if (and failure (eq? (failure-kind failure) 'quota))
        (reply-with-failure reply
          (make-failure 'quota
            (format "the ChatGPT account ~a is at a usage limit: ~a (see https://chatgpt.com/settings/usage)" name
              (failure-message failure))
            (failure-status failure) (failure-retryable? failure) (failure-retry-after failure)))
        reply)))

;; A token that is refused before its time is renewed, and the request sent once more.
(define (%answered name subject model request)
  (let*-values ([(token lasts) (access-token name #f)]
                [(reply) (%ask name subject token model request)])
    (let ([failure (reply-failure reply)])
      (if (and failure (eqv? (failure-status failure) 401) (null? (reply-parts reply)))
          (let-values ([(renewed lasts) (access-token name token)])
            (if (string=? renewed token) reply (%ask name subject renewed model request)))
          reply))))

(define (%answer request)
  (let-values ([(model name) (%split (request-model request))])
    (let ([subject (account-field (%sign-in-of name) "subject")]
          [session (request-session request)])
      (when session (%settle! session model name subject))
      (let ([reply (%answered name subject model request)])
        (%refresh-catalog! name)
        (%named name reply)))))

(define %chatgpt (make-provider "chatgpt" %answer))


;;; Signing in, for Chai's clients

(define (%check-name name)
  (unless (account-name? name)
    (error #f (format "~a cannot name an account: use small letters, digits, - and _" name))))

(define (%accounts)
  (map (lambda (name)
         (guard (c [#t `(("name" . ,name) ("signed-in" . #f))])
           (let* ([found (read-account name)] [email (account-field found "email")])
             `(("name" . ,name) ("signed-in" . ,(signed-in? found))
               ,@(if (string? email) `(("as" . ,email)) '())))))
    (account-names)))

(define (%sign-in name show pasted refuse keep)
  (%check-name name)
  (let-values ([(email models)
                (sign-in! name
                  (lambda (address redirect hinted)
                    (show `(("address" . ,hinted) ("paste" . "Address")
                            ("note" . "Is the browser on another computer? It ends at a page that does not load. \
                                       Paste its address here."))))
                  pasted refuse keep)])
    email))

(define (%sign-out name)
  (%check-name name)
  (if (sign-out! name) #t "You can disconnect Chai in ChatGPT's settings, under Usage."))

(tables:set! models:providers "chatgpt" (lambda () (load-catalogs!) %chatgpt))

(tables:set! models:sign-ins "chatgpt"
  (models:make-sign-in "ChatGPT" "https://chatgpt.com/settings/usage" %accounts %sign-in %sign-out))

(advice-add! models:check-choice
  (lambda (next name level)
    (next name level)
    (cond [(%ours name) => (lambda (id) (let-values ([(model account) (%split id)]) (%sign-in-of account)))])))

;; What the user chooses is saved with the account it asks with.
(advice-add! sessions:choose!
  (lambda (next session key name effort)
    (cond
      [(%ours name) =>
       (lambda (id)
         (let*-values ([(model account) (%split id)])
           (%bind! session (and key (string-append "chatgpt:" key)) account
             (account-field (%sign-in-of account) "subject"))
           (next session key (string-append "chatgpt/" model "@" account) effort)))]
      [else (next session key name effort)])))

;; A session that is yet to be given its account shows the one it would get.
(advice-add! models:name-of
  (lambda (next s)
    (let ([name (next s)])
      (if (%unsettled? name) (string-append name "@" (%default-account)) name))))
