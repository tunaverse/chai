(library (chai engine commands)
  (export
    session-id? create! delete! fork! sessions send-message! take-back-messages! end-turn! go-on!
    answer-request! move-to! label-record! tree-of history-of change! ask-for-context!
    watch-from)
  (import (chezscheme) (json) (chai engine json) (chai engine errors) (chai engine system) (chai engine files) (chai engine state)
    (chai engine storage) (chai engine store) (chai engine tree) (chai engine registry) (chai engine core)
    (only (chai engine sessions) turn-ending) (chai engine status))

  ;; REQUEST is a client's id for what it asks, or #f. What is asked again
  ;; with the same one is not done again, and is answered as it was.

  (define (from engine) (storage (engine-store engine)))

  (define (save-one! engine session type body request . files)
    (let ([saved (car (save! (engine-store engine) session #f
                        (list (draft type body request (if (null? files) '() (car files))))))])
      (wake-session! engine session)
      saved))

  (define (earlier engine session request)
    (let ([row (and request (stored-request (from engine) session request))])
      (and row (record->json row))))

  ;; It names a folder too.
  (define (session-id? id)
    (define (plain? c)
      (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\. #\- #\_))))
    (and (string? id) (<= 1 (string-length id) 200) (for-all plain? (string->list id))
         (not (char=? (string-ref id 0) #\.))))

  (define (create! engine session folder settings environment)
    (unless (stored-session-exists? (from engine) session)
      (unless (file-directory? folder) (error 'create-session! "there is no such folder" folder))
      (save! (engine-store engine) session 0
        (append
          (list
            (draft "created"
              (object (field "folder" folder)
                (field "environment" (without-keys (engine-registry engine) environment)))))
          (if (null? settings) '() (list (draft "settings" (settings-to-save engine settings))))))
      (void)))

  ;; A turn that has ended can still have its last hooks to run.
  (define hooks-patience 15000)

  (define (refuse-working session) (refuse 'working "the session is working; cancel it first" session))

  ;; One that waits for its user can have begun what would go on without it: a
  ;; command, or a change to a file that it has locked.
  (define (end-calls! engine session)
    (define store (engine-store engine))
    (define end (+ (monotonic-milliseconds) hooks-patience))
    (define (begun?)
      (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'unreadable)) #f])
        (exists (lambda (c) (eq? (call-state-status c) 'started)) (state-calls (state-of engine session)))))
    (when (begun?)
      (when (engine-problem engine)
        (refuse 'working (string-append "what the session began cannot be ended: " (engine-problem engine)) session))
      (end-turn! engine session #f #f)
      (let loop ()
        (let ([version (version-of engine session)] [left (- end (monotonic-milliseconds))])
          (when (or (begun?) (session-busy? engine session))
            (unless (> left 0) (refuse-working session))
            (wait-store! store (lambda () (not (= version (session-version store session)))) left)
            (loop))))))

  ;; The children go too, so none of them may be at work either.
  (define (delete! engine session)
    (define (family session)
      (cons session (apply append (map family (stored-children (from engine) session)))))
    (define (check-at-rest sessions)
      (for-each (lambda (session) (when (session-busy? engine session) (refuse-working session))) sessions))
    (when (stored-session-exists? (from engine) session)
      (let ([sessions (family session)])
        (check-at-rest sessions)
        (for-each (lambda (session) (end-calls! engine session)) sessions)
        (check-at-rest sessions)
        (for-each
          (lambda (session)
            (delete-session! (engine-store engine) session)
            (remove-work-folder! (engine-folder engine) session))
          (reverse sessions)))))

  (define all 1000000)

  ;; No more than LIMIT, unless it is #f.
  (define (sessions engine limit active id)
    (map (lambda (row)
           (object (field "session" (vector-ref row 0)) (field "created" (vector-ref row 1))
             (field "active" (vector-ref row 2)) (optional "parent" (vector-ref row 3))
             (field "working" (session-busy? engine (vector-ref row 0)))
             (string->json (vector-ref row 4))))
         (stored-session-list (from engine) (or limit all) active id)))

  (define (fork! engine session at to)
    (define end (state-end (state-of engine session)))
    (define chosen (or at end))
    (if chosen
        (let ([place (place-of (engine-store engine) session chosen)])
          (copy-session! (engine-store engine) session (place-id place)
            (told-at (engine-store engine) session (place-branch place) #f) to)
          (place-messages place))
        (begin (copy-session! (engine-store engine) session #f #f to) '())))

  (define (send-message! engine session content mode author request)
    (let-values ([(parts files) (content->parts content)])
      (save-one! engine session "user-message"
        (object (field "parts" parts) (field "mode" mode) (field "author" author)) request files)))

  (define (ids-of pending) (list->vector (map pending-id pending)))

  (define (messages-of engine session ids)
    (map (lambda (id)
           (object (field "id" id)
             (json-ref (record->json (stored-record (from engine) session id)) "body")))
         (items ids)))

  ;; An empty one is saved for a request, so that asking again does not take
  ;; what has come since.
  (define (take-back-messages! engine session request)
    (define ids '#())
    (unless (earlier engine session request)
      (save-when! (engine-store engine) session
        (lambda (s)
          (set! ids (ids-of (state-pending s)))
          (and (or request (pair? (state-pending s)))
               (list (draft "taken-back" (object (field "messages" ids)) request)))))
      (wake-session! engine session))
    (let ([saved (earlier engine session request)])
      (messages-of engine session (if saved (json-ref saved "body" "messages") ids))))

  ;; Ends TURN, or the one there is when it is #f, and takes back what
  ;; waits. For a turn that has ended it gives what the cancel of it took.
  (define (end-turn! engine session turn request)
    (define ids #f)
    (define (take type s)
      (set! ids (ids-of (state-pending s)))
      (list (turn-ending type s request)))
    (define (record-of-this)
      (let* ([turn (or turn (state-turn (state-of engine session)))]
             [row (record-of-turn (from engine) session turn)])
        (and row (record->json row))))
    (unless (earlier engine session request)
      (stop-turn! engine session
        (lambda (s)
          (set! ids #f)
          (cond
            [(not (= (or turn (state-turn s)) (state-turn s))) #f]
            [(and (state-open? s) (not (state-cancelled? s))) (take "cancel" s)]
            [(and (not (state-open? s)) (pair? (state-pending s))) (take "taken-back" s)]
            [else #f]))))
    (messages-of engine session
      (cond
        [(earlier engine session request) => (lambda (r) (json-ref r "body" "messages"))]
        [ids ids]
        [else (json-ref (record-of-this) "body" "messages")])))

  ;; Also after the engine failed on the session, when there may be nothing
  ;; that a record could say.
  (define (go-on! engine session turn author request)
    (define turn-now (or turn (state-turn (state-of engine session))))
    (cond
      [(and (session-trouble engine session) (not (state-stopped? (state-of engine session))))
       (wake-session! engine session)
       #f]
      [else
       (save-one! engine session "continue" (object (field "turn" turn-now) (field "author" author))
         request)]))

  (define (answer-request! engine session id value words author request)
    (define asked
      (find (lambda (r) (string=? (asked-id r) id)) (state-requests (state-of engine session))))
    (when (and asked (string=? (asked-kind asked) "approval") (not (member value '("allow" "deny"))))
      (refuse 'out-of-date "an approval is answered with allow or deny, not" value))
    (save-one! engine session "answer"
      (object (field "request" id) (field "value" value) (optional "words" words)
        (field "author" author))
      request))

  (define (change! engine session settings request)
    (save-one! engine session "settings" (settings-to-save engine settings) request))

  (define (ask-for-context! engine session how request)
    (save-one! engine session "context-asked" (object (field "how" how)) request))

  (define (label-record! engine session id text request)
    (unless (stored-record (from engine) session id)
      (refuse 'out-of-date "there is no such record" id))
    (save-one! engine session "label" (object (field "on" id) (optional "text" text)) request))

  ;; FROM is the end that the client saw. It must still be the end, or a move
  ;; sent twice would leave what came between. SUMMARY is #f, #t, or what the
  ;; summary is to look for. Gives now, after-summary or nowhere, and the
  ;; messages that the user chose to say again.
  (define (move-to! engine session to end summary request)
    (define store (engine-store engine))
    (define place (place-of store session to))
    (define until (+ (monotonic-milliseconds) hooks-patience))
    (define (worth-a-summary? s)
      (let ([since (left-since store session (state-end s) (place-id place))])
        (exists (lambda (i) (and (> (item-n i) since) (memq (item-kind i) '(user reply result left))))
          (state-items s))))
    (define (moved s)
      (draft "moved"
        (object (field "from" (state-end s))
          (optional "told" (told-at store session (place-branch place) #f))
          (field "waiting" (ids-of (state-pending s))))
        request))
    (define (summary-asked s)
      (draft "summary-asked"
        (object (field "to" (place-id place))
          (optional "instructions" (and (string? summary) summary)))
        request))
    (define (try)
      (define s (state-of engine session))
      (define before (earlier engine session request))
      (cond
        [before (if (string=? (json-ref before "type") "moved") 'now 'after-summary)]
        [(not (equal? (or end (state-end s)) (state-end s)))
         (refuse 'out-of-date "the session has gone on since" end)]
        [(not (or (idle? s) (and (state-held s) (state-stopped? s) (not (state-halted s))))) (refuse-working session)]
        [(session-busy? engine session)
         (when (> (monotonic-milliseconds) until) (refuse-working session))
         (pause! 5)
         (try)]
        [(same-conversation? s (place-branch place)) 'nowhere]
        ;; Before the first record there is nothing to hang the move from.
        [(not (place-id place)) (refuse 'out-of-date "there is nothing before this" to)]
        [else
         (let* ([ask? (and summary (worth-a-summary? s))]
                [saved
                 (if ask?
                     (save! store session (state-n s) (list (summary-asked s)))
                     (save! store session (state-n s) (list (moved s)) (place-branch place)))])
           (cond
             [saved (wake-session! engine session) (if ask? 'after-summary 'now)]
             [else (try)]))]))
    (let ([moved (try)]) (values moved (place-messages place))))

  (define (tree-of engine session)
    (let ([state (state-of engine session)])
      (let-values ([(nodes at) (tree-nodes (engine-store engine) session state)])
        (object (field "through" (state-n state)) (optional "end" (state-end state))
          (optional "at" at) (field "nodes" (list->vector nodes))))))

  (define page 200)

  (define (history-of engine session end limit)
    (history (engine-store engine) session (or end (state-end (state-of engine session))) (or limit page)))

  ;; A client that has every record through number N, whose id was ID. A copy
  ;; of the database put back can hold other records under those numbers; it
  ;; is then told everything again.
  (define (watch-from engine session n id)
    (unless (stored-session-exists? (from engine) session)
      (refuse 'no-session "there is no such session" session))
    (let ([known (and (> n 0) (stored-record-at (from engine) session n))])
      (make-watch engine session (if (and known (equal? (stored-id known) id)) n 0)))))
