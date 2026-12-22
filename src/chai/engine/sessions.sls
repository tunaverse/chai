(library (chai engine sessions)
  (export child-session create-child-session! session-named session-children session-present? send-message!
    cancel-session!
    wait-for-session session-last-reply
    save-branch-data! branch-data save-session-data! session-data
    post-message! child-id spent->json last-words turn-ending finished?)
  (import (chezscheme) (ai) (chai engine json) (chai engine errors) (chai engine files)
    (chai engine settings) (chai engine state) (chai engine next-step) (chai engine storage)
    (chai engine store) (chai engine tree) (chai engine registry) (chai engine core))

  (define most-depth 3)

  ;; The session with this id, or #f.
  (define (session-named id)
    (define engine (engine-here 'session-named))
    (check-text 'session-named id)
    (and (stored-session-exists? (storage (engine-store engine)) id) (view-of engine id (state-of engine id))))

  ;; Those that its calls began.
  (define (session-children session)
    (check-session 'session-children session)
    (let ([engine (session-engine session)])
      (map (lambda (id) (make-session engine id (session-folder session)))
           (stored-children (storage (engine-store engine)) (session-id session)))))

  (define (check-session who session)
    (unless (session? session) (assertion-violationf who "~s is not a session" session)))
  (define (check-text who value)
    (unless (string? value) (assertion-violationf who "~s is not a string" value)))

  (define (state-of-session session) (state-of (session-engine session) (session-id session)))
  (define (store-of session) (engine-store (session-engine session)))

  ;; It follows from the call's, so that a call that is run again finds the
  ;; session it made.
  (define (child-id session call) (string-append session "." call))

  (define (child-session call)
    (let ([parent (call-session call)])
      (make-session (session-engine parent) (child-id (session-id parent) (call-id call))
        (session-folder parent))))

  (define (session-present? session)
    (check-session 'session-present? session)
    (stored-session-exists? (storage (store-of session)) (session-id session)))

  (define (depth engine state)
    (let ([parent (state-parent state)])
      (if (and parent (stored-session-exists? (storage (engine-store engine)) (car parent)))
          (+ 1 (depth engine (state-of engine (car parent))))
          0)))

  ;; An agent whose context is parent goes on with a copy of the conversation
  ;; of the call's session, as it was before the reply that made the call.
  (define create-child-session!
    (case-lambda
      [(call) (create-child-session! call '())]
      [(call settings)
       (define who 'create-child-session!)
       (define child (child-session call))
       (define engine (session-engine child))
       (define given (settings->json settings))
       (unless given (assertion-violationf who "~s is not a list of settings" settings))
       (unless (session-present? child)
         (let* ([parent (state-of-session (call-session call))] [registry (registry-of engine parent)]
                [problem (wrong-settings registry given)])
           (when problem (error who problem))
           (when (>= (depth engine parent) most-depth)
             (errorf who "sessions can be nested no deeper than ~a" most-depth))
           (let* ([from (field "parent"
                          (object (field "session" (session-id (call-session call))) (field "call" (call-id call))))]
                  [chosen (settings-to-save registry given (state-setting parent "provider"))]
                  [layer
                   (lambda (name settings)
                     (draft "settings" (object (field "layer" name) (field "settings" settings))))]
                  ;; What its parent runs with, over which its own agent goes.
                  [inherited
                   (layer "configured"
                     (without-fields (merge-settings (state-settings parent) (turn-settings parent)) not-inherited))])
             (if (equal? (json-ref chosen "agent" "context") "parent")
                 (copy-session-patiently! (engine-store engine) (session-id (call-session call)) (state-asked parent)
                   (session-id child)
                   (object from (optional "told" (works-elsewhere parent parent)))
                   (list inherited
                     (layer "chosen"
                       (append chosen
                         (map (lambda (s) (cons (car s) 'null))
                              (without-fields (state-chosen parent) (cons "environment" (map car chosen))))))))
                 (engine-save! engine (session-id child) 0
                   (draft "created"
                     (object (field "folder" (call-folder call)) (field "environment" (session-environment parent)) from))
                   inherited (layer "chosen" chosen))))))
       child]))

  (define not-inherited
    '("name" "environment" "archived" "metadata" "plugins" "agent" "rules" "prompt" "steps" "minutes" "cost"))

  ;; What the hooks make of what is sent, or #f when they leave it.
  (define (content-by-hooks engine session content origin)
    (define state (state-of engine session))
    (let loop ([hooks (registered-hooks (registry-of engine state) 'message)] [changed #f])
      (if (null? hooks)
          changed
          (let* ([result
                  (run-hook engine (car hooks) (lambda () #f) (view-of engine session state) (or changed content)
                    origin)]
                 [said (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(and (not said) (eq? (car result) 'returned)) (loop (cdr hooks) changed)]
              [(or (string? said) (pair? said)) (loop (cdr hooks) said)]
              [(and (verdict? said) (eq? (verdict-kind said) 'deny)) (refuse 'refused (verdict-text said))]
              [else (refuse 'refused (hook-trouble (car hooks) result))])))))

  ;; MORE is what the record says besides its parts. What was typed is kept
  ;; when something else is sent. SAVE! is save!, or save-patiently! for one
  ;; that waits for a full disk.
  (define (post-message! save! engine session content origin more request)
    (define changed (content-by-hooks engine session content origin))
    (define typed (and changed (string? content) (not (json-ref more "typed")) content))
    (let-values ([(parts files) (content->parts (or changed content))])
      (let ([saved
             (save! (engine-store engine) session #f
               (list
                 (draft "user-message"
                   (object (field "parts" parts) (optional "typed" typed) more (field "origin" origin))
                   request files)))])
        (wake-session! engine session)
        (car saved))))

  (define message-options '(request mode label settings waits))

  ;; OPTIONS are a list of them with their values. With the request of an
  ;; earlier message nothing is sent, so a call that is run again can send
  ;; again.
  (define send-message!
    (case-lambda
      [(session content) (send-message! session content '())]
      [(session content options)
       (define who 'send-message!)
       (define (option name) (cond [(assq name options) => cdr] [else #f]))
       (check-session who session)
       (unless (and (list? options) (for-all (lambda (o) (and (pair? o) (memq (car o) message-options))) options))
         (assertion-violationf who "~s is not a list of some of ~s with their values" options message-options))
       (let ([engine (session-engine session)] [settings (settings->json (or (option 'settings) '()))]
             [mode (or (option 'mode) 'follow-up)])
         (unless (memq mode '(steer follow-up)) (assertion-violationf who "~s is not steer or follow-up" mode))
         (unless settings (assertion-violationf who "~s is not a list of settings" (option 'settings)))
         (let ([problem
                (or (wrong-settings (registry-of engine (state-of-session session)) settings)
                    (message-settings-problem (symbol->string mode) settings))])
           (when problem (assertion-violation who problem)))
         (post-message! save-patiently! engine (session-id session) content (object (field "kind" "plugin"))
           (object (field "mode" (symbol->string mode)) (optional "label" (option 'label))
             (if (null? settings) '() (field "settings" settings))
             (if (option 'waits) (field "waits" #t) '()))
           (option 'request)))
       (void)]))

  ;; Names the turn, so that who asks again to cancel it is told what this took.
  (define (turn-ending type s request)
    (draft type
      (object (field "turn" (state-turn s))
        (field "messages" (list->vector (map pending-id (state-pending s)))))
      request))

  (define (cancel-session! session)
    (check-session 'cancel-session! session)
    (when (session-present? session)
      (stop-turn! (session-engine session) (session-id session)
        (lambda (s)
          (cond
            [(and (state-open? s) (not (state-cancelled? s))) (list (turn-ending "cancel" s #f))]
            [(pair? (state-pending s)) (list (turn-ending "taken-back" s #f))]
            [else #f])))))

  ;; Waits until the session has nothing to do and no work of it goes on,
  ;; and gives why its last turn
  ;; ended: done, cancelled, failed, refused, cut or limit; and what it
  ;; says of that, or #f.
  (define (wait-for-session session)
    (check-session 'wait-for-session session)
    (let ([store (store-of session)] [engine (session-engine session)] [id (session-id session)])
      (let loop ()
        (let ([version (version-of engine id)] [state (state-of engine id)])
          (cond
            [(not (finished? state))
             (wait-store! store (lambda () (not (= version (session-version store id)))))
             (loop)]
            [(state-ended state)
             => (lambda (ended)
                  (values (string->symbol (json-ref ended "reason")) (json-ref ended "message")))]
            [else (values 'cancelled #f)])))))

  (define (finished? state) (and (idle? state) (null? (state-works state))))

  (define (last-words state)
    (let ([reply (find (lambda (i) (eq? (item-kind i) 'reply)) (state-items state))])
      (and reply (reply-text (item-value reply)))))

  (define (session-last-reply session)
    (check-session 'session-last-reply session)
    (last-words (state-of-session session)))

  (define (spent->json state)
    (list->vector
      (map (lambda (e)
             (object (field "provider" (caar e)) (field "model" (cdar e))
               (map cons '("uncached" "cache-read" "cache-write" "output") (list-head (cdr e) 4))
               (optional "cost" (list-ref e 5))))
           (reverse (state-spent state)))))

  ;; After a move it is as it was there.
  (define (save-branch-data! session name value)
    (check-session 'save-branch-data! session)
    (check-text 'save-branch-data! name)
    (engine-save! (session-engine session) (session-id session) #f
      (draft "plugin-data" (object (field "name" name) (field "value" value))))
    (void))
  (define (branch-data session name)
    (check-session 'branch-data session)
    (check-text 'branch-data name)
    (cond [(assoc name (state-data (state-of-session session))) => cdr] [else #f]))

  (define (save-session-data! session name value)
    (check-session 'save-session-data! session)
    (check-text 'save-session-data! name)
    (engine-save! (session-engine session) (session-id session) #f
      (draft "settings"
        (object (field "layer" "chosen") (field "settings" (object (field "plugins" (object (field name value))))))))
    (void))
  (define (session-data session name)
    (check-session 'session-data session)
    (check-text 'session-data name)
    (json-ref (session-setting (state-of-session session) "plugins") name)))
