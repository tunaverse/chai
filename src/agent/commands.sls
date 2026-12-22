;;; Everything a client can ask of an agent, whether it is in this process or
;;; not. What cannot be done raises a session-error that says why.
(library (agent commands)
  (export
    create! delete! fork! sessions send-message! take-back-messages! end-turn! go-on!
    answer-request! move-to! label-record! tree-of history-of change! ask-for-context!
    watch-from watch-last)
  (import (chezscheme) (json) (agent json) (agent errors) (agent system) (agent files) (agent state)
    (agent storage) (agent store) (agent tree) (agent registry) (agent engine) (agent status))

  ;; REQUEST is a client's id for what it asks, or #f. What is asked again
  ;; with the same one is not done again, and is answered as it was.

  (define (from agent) (storage (agent-store agent)))

  (define (save-one! agent session type body request . files)
    (let ([saved (car (save! (agent-store agent) session #f #f
                        (list (draft type body request (if (null? files) '() (car files))))))])
      (wake-session! agent session)
      saved))

  (define (earlier agent session request)
    (let ([row (and request (stored-request (from agent) session request))])
      (and row (record->json row))))

  ;; ---------------------------------------------------------------- sessions

  (define (create! agent session folder settings environment)
    (unless (stored-session-exists? (from agent) session)
      (save! (agent-store agent) session 0 #f
        (append
          (list
            (draft "created" (object (field "folder" folder) (field "environment" environment))))
          (if (null? settings) '() (list (draft "settings" settings)))))
      (void)))

  ;; The children go too, so none of them may be at work either.
  (define (delete! agent session)
    (define (family session)
      (cons session (apply append (map family (stored-children (from agent) session)))))
    (when (stored-session-exists? (from agent) session)
      (let ([sessions (family session)])
        (for-each
          (lambda (session)
            (when (session-busy? agent session)
              (refuse 'working "the session is working; cancel it first" session)))
          sessions)
        (for-each
          (lambda (session)
            (delete-session! (agent-store agent) session)
            (remove-work-folder! (agent-folder agent) session))
          (reverse sessions)))))

  (define (sessions agent limit active id)
    (map (lambda (row)
           (object (field "session" (vector-ref row 0)) (field "created" (vector-ref row 1))
             (field "active" (vector-ref row 2)) (optional "parent" (vector-ref row 3))
             (field "working" (session-busy? agent (vector-ref row 0)))
             (string->json (vector-ref row 4))))
         (stored-session-list (from agent) limit active id)))

  ;; Gives the messages that the user chose to say again, if any.
  (define (fork! agent session at to)
    (define end (state-end (state-of agent session)))
    (define chosen (or at end))
    (if chosen
        (let ([place (place-of (agent-store agent) session chosen)])
          (copy-session! (agent-store agent) session (place-id place)
            (told-at (agent-store agent) session (place-branch place) #f) to)
          (place-messages place))
        (begin (copy-session! (agent-store agent) session #f #f to) '())))

  ;; ---------------------------------------------------------------- the queue and the turn

  (define (send-message! agent session content mode author request)
    (let-values ([(parts files) (content->parts content)])
      (save-one! agent session "user-message"
        (object (field "parts" parts) (field "mode" mode) (field "author" author)) request files)))

  (define (ids-of pending) (list->vector (map pending-id pending)))

  ;; What records once took back, as it was sent.
  (define (messages-of agent session ids)
    (map (lambda (id)
           (object (field "id" id)
             (json-ref (record->json (stored-record (from agent) session id)) "body")))
         (items ids)))

  (define (take-back-messages! agent session request)
    (let ([before (earlier agent session request)])
      (messages-of agent session
        (if before
            (json-ref before "body" "messages")
            (let ([ids '#()])
              (save-when! (agent-store agent) session #f
                (lambda (s)
                  (set! ids (ids-of (state-pending s)))
                  ;; An empty one is saved for the request, so that asking
                  ;; again does not take what has come since.
                  (and (or request (not (equal? ids '#())))
                       (list (draft "taken-back" (object (field "messages" ids)) request)))))
              (wake-session! agent session)
              ids)))))

  ;; Ends TURN, or the one there is when it is #f, and takes back what
  ;; waits. For a turn that has ended it gives what the cancel of it took.
  (define (end-turn! agent session turn request)
    (define taken #f)
    (define before (earlier agent session request))
    (unless before
      (stop-turn! agent session
        (lambda (s)
          (define this? (or (not turn) (= turn (state-turn s))))
          (define ids (ids-of (state-pending s)))
          (define body (object (field "turn" (state-turn s)) (field "messages" ids)))
          (define (take type) (set! taken ids) (list (draft type body request)))
          (set! taken #f)
          (cond
            [(and this? (state-open? s) (not (state-cancelled? s))) (take "cancel")]
            [(and this? (not (state-open? s)) (pair? (state-pending s))) (take "taken-back")]
            [else #f]))))
    (messages-of agent session
      (cond
        [before (json-ref before "body" "messages")]
        [taken taken]
        [else
         (let* ([turn (or turn (state-turn (state-of agent session)))]
                [row (record-of-turn (from agent) session turn)])
           (and row (json-ref (record->json row) "body" "messages")))])))

  ;; Also after the agent failed on the session, when there may be nothing
  ;; that a record could say.
  (define (go-on! agent session turn author request)
    (define turn-now (or turn (state-turn (state-of agent session))))
    (cond
      [(and (session-trouble agent session) (not (state-held (state-of agent session))))
       (wake-session! agent session)
       #f]
      [else
       (save-one! agent session "continue" (object (field "turn" turn-now) (field "author" author))
         request)]))

  (define (answer-request! agent session id value words author request)
    (define asked
      (find (lambda (r) (string=? (asked-id r) id)) (state-requests (state-of agent session))))
    (when (and asked (string=? (asked-kind asked) "approval") (not (member value '("allow" "deny"))))
      (refuse 'out-of-date "an approval is answered with allow or deny, not" value))
    (save-one! agent session "answer"
      (object (field "request" id) (field "value" value) (optional "words" words)
        (field "author" author))
      request))

  (define (change! agent session settings request)
    (save-one! agent session "settings" settings request))

  ;; HOW: summary or reload.
  (define (ask-for-context! agent session how request)
    (save-one! agent session "context-asked" (object (field "how" how)) request))

  ;; ---------------------------------------------------------------- the tree

  (define (label-record! agent session id text request)
    (unless (stored-record (from agent) session id)
      (refuse 'out-of-date "there is no such record" id))
    (save-one! agent session "label" (object (field "on" id) (optional "text" text)) request))

  ;; A turn that has ended can still have its last hooks to run.
  (define hooks-patience 15000)

  ;; FROM is the end that the client saw. It must still be the end, or a move
  ;; sent twice would leave what came between. SUMMARY is #f, #t, or what the
  ;; summary is to look for. Gives now, after-summary or nowhere, and the
  ;; messages that the user chose to say again.
  (define (move-to! agent session to end summary request)
    (define store (agent-store agent))
    (define place (place-of store session to))
    (define until (+ (monotonic-milliseconds) hooks-patience))
    (define (working) (refuse 'working "the session is working; cancel it first" session))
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
      (define s (state-of agent session))
      (define before (earlier agent session request))
      (cond
        [before (if (string=? (json-ref before "type") "moved") 'now 'after-summary)]
        [(not (equal? (or end (state-end s)) (state-end s)))
         (refuse 'out-of-date "the session has gone on since" end)]
        [(not (or (idle? s) (memq (state-held s) '(move failed)))) (working)]
        [(session-busy? agent session)
         (when (> (monotonic-milliseconds) until) (working))
         (pause! 5)
         (try)]
        [(same-conversation? s (place-branch place)) 'nowhere]
        ;; Before the first record there is nothing to hang the move from.
        [(not (place-id place)) (refuse 'out-of-date "there is nothing before this" to)]
        [else
         (let* ([ask? (and summary (worth-a-summary? s))]
                [saved
                 (if ask?
                     (save! store session (state-n s) #f (list (summary-asked s)))
                     (save! store session (state-n s) #f (list (moved s)) (place-branch place)))])
           (cond
             [saved (wake-session! agent session) (if ask? 'after-summary 'now)]
             [else (try)]))]))
    (let ([moved (try)]) (values moved (place-messages place))))

  (define (tree-of agent session)
    (let ([state (state-of agent session)])
      (let-values ([(nodes at) (tree-nodes (agent-store agent) session state)])
        (object (field "through" (state-n state)) (optional "end" (state-end state))
          (optional "at" at) (field "nodes" (list->vector nodes))))))

  (define (history-of agent session end limit)
    (history (agent-store agent) session (or end (state-end (state-of agent session))) limit))

  ;; ---------------------------------------------------------------- watching

  ;; A client that has every record through number N, whose id was ID. A copy
  ;; of the database put back can hold other records under those numbers; it
  ;; is then told everything again.
  (define (watch-from agent session n id)
    (unless (stored-session-exists? (from agent) session)
      (refuse 'no-session "there is no such session" session))
    (let ([known (and (> n 0) (stored-record-at (from agent) session n))])
      (make-watch agent session (if (and known (equal? (stored-id known) id)) n 0))))

  ;; A client that wants the LIMIT last records of the branch and what comes
  ;; after them. Gives the watch, the records, and the end to ask history-of
  ;; for those before them, or #f.
  (define (watch-last agent session limit)
    (let ([s (state-of agent session)])
      (let-values ([(records before) (history (agent-store agent) session (state-end s) limit)])
        (values (make-watch agent session (state-n s)) records before)))))
