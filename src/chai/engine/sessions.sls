(library (chai engine sessions)
  (export child-session create-child-session! session-named session-children session-present? send-message!
    cancel-session!
    wait-for-session session-last-reply
    save-branch-data! branch-data save-session-data! session-data
    post-message! origin-from child-id children-of-call spent->json last-words turn-ending finished? work-session)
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
  ;; session it made. A call that makes several names each: no call's id has
  ;; a -, so none is taken for that of another call.
  (define child-id
    (case-lambda
      [(session call) (string-append session "." call)]
      [(session call name) (string-append session "." call "-" name)]))
  (define (step-name? name)
    (and (string? name) (<= 1 (string-length name) 60)
         (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\_)))) (string->list name))))

  ;; Of those that CALL makes, the one with the NAME, or that without one.
  (define child-session
    (case-lambda
      [(call) (child-session call #f)]
      [(call name)
       (unless (or (not name) (step-name? name))
         (assertion-violationf 'child-session "~s is not a name of letters, digits, - and _" name))
       (let* ([parent (call-session call)] [id (session-id parent)])
         (make-session (session-engine parent)
           (if name (child-id id (call-id call) name) (child-id id (call-id call))) (session-folder parent)))]))

  ;; The ids of the sessions that do the work of the call ID in SESSION. CHILD
  ;; is the one that its tool named for that, or #f.
  (define (children-of-call engine session id child)
    (define from (storage (engine-store engine)))
    (define named (child-id session id ""))
    (define n (string-length named))
    (define one (or child (child-id session id)))
    (append (if (stored-session-exists? from one) (list one) '())
      (filter (lambda (s) (and (> (string-length s) n) (string=? (substring s 0 n) named))) (stored-children from session))))

  ;; The session that does all of the work W, or #f.
  (define (work-session engine session w)
    (or (work-child w)
        (and (work-begun w)
             (let ([id (child-id session (work-call w))])
               (and (stored-session-exists? (storage (engine-store engine)) id) id)))))

  (define (session-present? session)
    (check-session 'session-present? session)
    (stored-session-exists? (storage (store-of session)) (session-id session)))

  (define (depth engine state)
    (let ([parent (state-parent state)])
      (if (and parent (stored-session-exists? (storage (engine-store engine)) (car parent)))
          (+ 1 (depth engine (state-of engine (car parent))))
          0)))

  ;; What a turn of the parent may still spend is the most that one of its
  ;; children may, whatever its agent has.
  (define (with-cost-left who parent settings)
    (define limit (state-setting parent "cost"))
    (define left (and limit (- limit (or (state-cost parent) 0))))
    (define own (or (json-ref settings "cost") (json-ref settings "agent" "cost")))
    (when (and left (<= left 0)) (errorf who "the turn reached its limit of $~a" limit))
    (if (and left (or (not own) (< left own))) (replace-fields settings (field "cost" left)) settings))

  ;; An agent whose context is parent goes on with a copy of the conversation
  ;; of the call's session, as it was before the reply that made the call. A
  ;; call that makes several gives each a NAME of its own, by which it finds
  ;; them when it is run again.
  (define create-child-session!
    (case-lambda
      [(call) (create-child-session! call '())]
      [(call settings) (create-child-session! call settings #f)]
      [(call settings name)
       (define who 'create-child-session!)
       (define child (child-session call name))
       (define engine (session-engine child))
       (define given (settings->json settings))
       (unless given (assertion-violationf who "~s is not a list of settings" settings))
       (when name (call-step! call name))
       (unless (session-present? child)
         (let* ([parent (state-of-session (call-session call))] [registry (registry-of engine parent)]
                [problem (wrong-settings registry given)])
           (when problem (error who problem))
           (when (>= (depth engine parent) most-depth)
             (errorf who "sessions can be nested no deeper than ~a" most-depth))
           (let* ([from (field "parent"
                          (object (field "session" (session-id (call-session call))) (field "call" (call-id call))))]
                  [chosen (with-cost-left who parent (settings-to-save registry given (state-setting parent "provider")))]
                  [layer
                   (lambda (name settings)
                     (draft "settings" (object (field "layer" name) (field "settings" settings))))]
                  ;; What its parent runs with, over which its own agent goes.
                  [inherited
                   (layer "configured"
                     (session-settings-only registry
                       (without-fields (merge-settings (state-settings parent) (turn-settings parent)) not-inherited)))])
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
    (through-hooks engine (registry-of engine state) 'message (lambda () #f) #f
      (lambda (changed) (list (view-of engine session state) (or changed content) origin))
      (lambda (said) (or (string? said) (pair? said) (denial? said)))
      (lambda (said hook changed next) (if (denial? said) (refuse 'refused (verdict-text said)) (next said)))
      (lambda (trouble hook changed next) (refuse 'refused trouble))))

  (define (words-of content)
    (if (string? content) content (apply string-append (map text-content (filter text? content)))))

  ;; MORE is what the record says besides its parts. What was typed is kept
  ;; when something else is sent. SAVE! is save!, or save-patiently! for one
  ;; that waits for a full disk.
  (define (post-message! save! engine session content origin more request)
    ;; One that was sent already is not for the hooks to refuse.
    (define changed
      (and (not (and request (stored-request (storage (engine-store engine)) session request)))
           (content-by-hooks engine session content origin)))
    (define typed (and changed (not (json-ref more "typed")) (words-of content)))
    (let-values ([(parts files) (content->parts (or changed content))])
      (let ([saved
             (save! (engine-store engine) session #f
               (list
                 (draft "user-message"
                   (object (field "parts" parts) (if (member typed '(#f "")) '() (field "typed" typed)) more (field "origin" origin))
                   request files)))])
        (wake-session! engine session)
        (car saved))))

  ;; For whom something is done, as a record says it. GIVEN is one of KINDS, or
  ;; an alist of kind and name; without it, it is for the plugin that asks.
  (define (origin-from who given kinds)
    (define kind (if (pair? given) (cond [(assq 'kind given) => cdr] [else #f]) given))
    (define name (and (pair? given) (cond [(assq 'name given) => cdr] [else #f])))
    (cond
      [(not given) (object (field "kind" "plugin") (optional "name" (plugin-name-here)))]
      [(and (memq kind kinds) (or (not name) (string? name)) (or name (not (eq? kind 'session)))
            (or (symbol? given) (for-all (lambda (e) (memq (car e) '(kind name))) given)))
       (object (field "kind" (symbol->string kind)) (optional "name" name))]
      [else (assertion-violationf who "~s is not an origin: one of ~s, with a name, which a session needs" given kinds)]))

  (define message-options '(request mode label settings waits origin))

  ;; OPTIONS are a list of them with their values. With the request of an
  ;; earlier message nothing is sent, so a call that is run again can send
  ;; again. ORIGIN is session or schedule, as origin-from takes it.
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
                (wrong-message-settings (registry-of engine (state-of-session session)) (symbol->string mode) settings)])
           (when problem (assertion-violation who problem)))
         (post-message! save-patiently! engine (session-id session) content (origin-from who (option 'origin) '(session schedule))
           (object (field "mode" (symbol->string mode)) (optional "label" (option 'label))
             (if (null? settings) '() (field "settings" settings))
             (if (option 'waits) (field "waits" #t) '()))
           (option 'request)))
       (void)]))

  ;; Names the turn, so that who asks again to cancel it is told what this took.
  (define (turn-ending type s request)
    (draft type
      (object (field "turn" (state-turn s))
        (field "messages" (ids-of (state-pending s))))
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

  ;; Waits until the session has nothing to do and no work of it goes on, and
  ;; gives why its last turn ended: done, cancelled, failed, refused, cut or
  ;; limit; and what it says of that, or #f.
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
