(library (chai engine commands)
  (export
    message-work! import!
    session-id? create! delete! fork! sessions session-entry take-back-messages! end-turn! go-on!
    answer-request! move-to! hide! label-record! tree-of history-of change! ask-for-context!
    watch-from user-origin)
  (import (chezscheme) (json) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine files) (chai engine state) (chai engine next-step) (chai engine storage)
    (chai engine store) (chai engine tree) (chai engine registry) (chai engine core)
    (only (chai engine sessions) turn-ending post-message! finished? work-session) (chai engine works) (chai engine status))

  ;; REQUEST is a client's id for what it asks, or #f. What is asked again
  ;; with the same one is not done again, and is answered as it was.

  (define (from engine) (storage (engine-store engine)))

  (define user-origin (object (field "kind" "user")))
  (define (chosen settings) (object (field "layer" "chosen") (field "settings" settings)))

  (define (save-one! engine session type body request . files)
    (let ([saved (car (save! (engine-store engine) session #f
                        (list (draft type body request (if (null? files) '() (car files))))))])
      (wake-session! engine session)
      saved))

  (define (earlier engine session request)
    (let ([row (and request (stored-request (from engine) session request))])
      (and row (record->json row))))
  ;; What DO gives, the place of what it saved, unless that was done before.
  (define (once engine session request do)
    (let ([before (earlier engine session request)])
      (if before (cons (json-ref before "n") (json-ref before "id")) (do))))

  ;; It names a folder too.
  (define (session-id? id)
    (define (plain? c)
      (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\. #\- #\_))))
    (and (string? id) (<= 1 (string-length id) 200) (for-all plain? (string->list id))
         (not (char=? (string-ref id 0) #\.))))

  (define (create! engine session folder settings environment)
    (unless (stored-session-exists? (from engine) session)
      (save! (engine-store engine) session 0
        (map (lambda (record) (draft (car record) (cdr record))) (session-beginning engine folder settings environment)))
      (void)))

  ;; A turn that has ended can still have its last hooks to run.
  (define hooks-patience 15000)

  (define (refuse-working session) (refuse 'working "the session is working; cancel it first" session))

  ;; One that waits for its user can have begun what would go on without it: a
  ;; command, or a change to a file that it has locked. So can work.
  (define (end-calls! engine session)
    (define store (engine-store engine))
    (define end (+ (monotonic-milliseconds) hooks-patience))
    (define (begun?)
      (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'unreadable)) #f])
        (let ([state (state-of engine session)])
          (or (pair? (state-works state)) (exists (lambda (c) (eq? (call-state-status c) 'started)) (state-calls state))))))
    (when (begun?)
      (when (engine-problem engine)
        (refuse 'working (string-append "what the session began cannot be ended: " (engine-problem engine)) session))
      (end-turn! engine session #f #f)
      (end-works! engine session #f)
      (let loop ()
        (let ([version (version-of engine session)] [left (- end (monotonic-milliseconds))])
          (when (or (begun?) (session-busy? engine session))
            (unless (> left 0) (refuse-working session))
            (wait-store! store (lambda () (not (= version (session-version store session)))) left)
            (loop))))))

  ;; The children go too. Those that its own work goes on in are ended with
  ;; that.
  (define (delete! engine session)
    (define (family session)
      (cons session (apply append (map family (stored-children (from engine) session)))))
    (define (check-at-rest sessions)
      (for-each (lambda (session) (when (session-busy? engine session) (refuse-working session))) sessions))
    (when (stored-session-exists? (from engine) session)
      (let ([sessions (family session)])
        (check-at-rest (list session))
        (for-each (lambda (session) (end-calls! engine session)) sessions)
        (check-at-rest sessions)
        (for-each
          (lambda (session)
            (delete-session! (engine-store engine) session)
            (remove-work-folder! (engine-folder engine) session))
          (reverse sessions)))))

  (define all 1000000)

  ;; UNFINISHED are the sessions that may have something to do. The others are
  ;; idle, and need not be read to say so.
  (define (row->entry engine row unfinished)
    (define session (vector-ref row 0))
    (define-values (activity why)
      (if (or (member session unfinished) (session-busy? engine session))
          (guard (c [(session-error? c) (values "unreadable" (condition-text c))]) (activity-of engine session))
          (values "idle" #f)))
    (object (field "session" session) (field "created" (vector-ref row 1)) (field "active" (vector-ref row 2))
      (optional "parent" (vector-ref row 3)) (field "activity" activity) (optional "reason" why)
      (string->json (vector-ref row 4))))

  ;; No more than LIMIT, unless it is #f, and only those that hold the text
  ;; SEARCH, unless that is.
  (define (sessions engine limit active id search)
    (define unfinished (unfinished-sessions (from engine)))
    (map (lambda (row) (row->entry engine row unfinished))
         (stored-session-list (from engine) (or limit all) active id (and search (not (string=? search "")) search))))
  ;; #f when it is gone.
  (define (session-entry engine session)
    (let ([row (stored-session (from engine) session)]) (and row (row->entry engine row (list session)))))

  ;; RECORDS without what they allow, which was said on another machine and
  ;; perhaps by somebody else. The mode is the one that a new session with this
  ;; agent has here.
  (define (without-permissions engine records)
    (define (settings-of r) (let ([settings (json-ref r "body" "settings")]) (if (pair? settings) settings '())))
    (define folder
      (let ([found
             (fold-left
               (lambda (found r) (let ([named (assoc "folder" (settings-of r))]) (if named (json-ref (cdr named)) found)))
               #f records)])
        (or found (json-ref (car records) "body" "folder"))))
    (define registry (registry-at engine (if (and (string? folder) (absolute-path? folder)) folder "/")))
    (define (stops? rule) (member (json-ref rule "effect") '("ask" "deny")))
    ;; MODE takes the place of the one in SETTINGS, unless it is #f. AS-HERE
    ;; gives what an agent of this machine is there.
    (define (changed settings mode as-here)
      (define (change s)
        (define value (cdr s))
        (cond
          [(string=? (car s) "mode") (optional "mode" mode)]
          [(string=? (car s) "rules")
           (field "rules" (if (vector? value) (list->vector (filter stops? (vector->list value))) 'null))]
          [(and (string=? (car s) "agent") (pair? value))
           (let* ([name (json-ref value "name")] [here (and (string? name) (find-agent registry name))])
             (field "agent" (changed value (and here (json-ref (as-here here) "mode")) values)))]
          [else (list s)]))
      (append (apply append (map change settings))
        (if (assoc "mode" settings) '() (optional "mode" mode))))
    (define (change-record r)
      (define settings (settings-of r))
      (define configured? (equal? (json-ref r "body" "layer") "configured"))
      (define mode (and configured? (json-ref (default-settings registry) "mode")))
      (define (as-here agent) (if configured? (agent-as-default registry agent) agent))
      (define (with name value fields) (map (lambda (f) (if (equal? (car f) name) (cons name value) f)) fields))
      (if (null? settings)
          r
          (with "body" (with "settings" (changed settings mode as-here) (json-ref r "body")) r)))
    (map change-record records))

  ;; What ends the work of imported records, and the calls that had begun there.
  ;; Work that no call began would else run with nobody asked. No tool is asked
  ;; what became of the rest, as it acts on what it saved, and that was written
  ;; on another machine and perhaps by somebody else.
  (define (ends-of-what-began state)
    (define lost "This was imported, and it is not known what became of it.")
    (define (parts text) (field "parts" (vector (object (field "type" "text") (field "text" text)))))
    (define (ended c outcome text)
      (draft "tool-result"
        (object (field "call" (call-state-id c)) (field "name" (call-state-name c)) (field "outcome" outcome) (parts text))))
    ;; What a call made ends before it does.
    (define (ends-of c)
      (append (apply append (map ends-of (nested-calls state (call-state-id c))))
        (list
          (if (eq? (call-state-status c) 'started)
              (ended c "unknown" lost)
              (ended c "not-run" "This was imported, and the call that made it has ended.")))))
    (define (ends-within c)
      (if (eq? (call-state-status c) 'started)
          (ends-of c)
          (apply append (map ends-within (nested-calls state (call-state-id c))))))
    (define (ends-of-work w)
      (define begun (work-begun w))
      (define (end outcome text) (draft "work-ended" (object (field "work" (work-name w)) (field "outcome" outcome) (parts text))))
      (if (and begun (not (eq? (call-state-status (begun-call begun)) 'started)))
          (list (end "cancelled" "This had not begun when it was exported, and does not begin here."))
          (list (end "unknown" lost)
            (draft "notice"
              (object (field "text" (format "It is not known what became of ~a." (work-name w))) (field "level" "warning")
                (field "work" (work-name w)))))))
    (append (apply append (map ends-within (remp call-state-by (open-calls state))))
      (apply append (map ends-of-work (state-works state)))))

  ;; As export gives them. A turn that they leave open waits for the user. A
  ;; parent must come first, as whoever follows them back would never end.
  (define (import! engine session records)
    (define (text? x) (and (string? x) (not (string=? x ""))))
    (define (part-is-safe? part) (let ([name (json-ref part "file")]) (or (not name) (content-name? name))))
    (define (record? r)
      (and (pair? r) (list? r) (for-all pair? r) (text? (json-ref r "id")) (text? (json-ref r "type"))
           (or (not (json-ref r "parent")) (text? (json-ref r "parent")))
           (member (json-ref r "unknown") '("ignore" "stop")) (fixnum? (json-ref r "version")) (fixnum? (json-ref r "time"))
           (let ([body (json-ref r "body")])
             (and (or (null? body) (pair? body)) (for-all part-is-safe? (items (json-ref body "parts")))))))
    (define (in-order?)
      (define ids (make-hashtable string-hash string=?))
      (for-all
        (lambda (r)
          (define id (json-ref r "id"))
          (and (not (hashtable-contains? ids id)) (or (not (json-ref r "parent")) (hashtable-contains? ids (json-ref r "parent")))
               (begin (hashtable-set! ids id #t) #t)))
        records))
    (define (as-it-was? state)
      (and (idle? state) (null? (state-allowed state)) (null? (state-questions state)) (not (state-parent state))))
    (unless (and (pair? records) (for-all record? records) (in-order?)) (refuse 'refused "these are not the records of a session"))
    (import-session! (engine-store engine) session (without-permissions engine records)
      (lambda (state)
        (append (ends-of-what-began state)
          (if (as-it-was? state) '() (list (draft "resumed" (object (field "after" "import"))))))))
    (wake-session! engine session))

  (define (fork! engine session at to)
    (define store (engine-store engine))
    (define state (state-of engine session))
    (define place (place-of store session (or at (state-end state))))
    (define files (told-at store session (place-branch place) #f))
    (define works (works-elsewhere (place-branch place) state))
    (define told (if (and files works) (string-append files "\n\n" works) (or files works)))
    (copy-session! store session (place-id place) to (optional "told" told) '())
    (place-messages place))

  (define (messages-of engine session ids)
    (map (lambda (id)
           (object (field "id" id)
             (json-ref (record->json (stored-record (from engine) session id)) "body")))
         (items ids)))

  ;; An empty one is saved for a request, so that asking again does not take
  ;; what has come since. ONLY names one message, or is #f for all.
  (define (take-back-messages! engine session only request)
    (define ids '#())
    (define (wanted s)
      (filter (lambda (p) (or (not only) (equal? (pending-id p) only))) (state-pending s)))
    (unless (earlier engine session request)
      (save-when! (engine-store engine) session
        (lambda (s)
          (set! ids (ids-of (wanted s)))
          (and (or request (pair? (wanted s)))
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
  (define (go-on! engine session turn origin request)
    (define turn-now (or turn (state-turn (state-of engine session))))
    (cond
      [(and (session-trouble engine session) (not (state-stopped? (state-of engine session))))
       (wake-session! engine session)
       #f]
      [else
       (save-one! engine session "continue" (object (field "turn" turn-now) (field "origin" origin))
         request)]))

  ;; GIVEN is what the user said: value, allow, deny or stop, with scope and
  ;; words, to an approval; or answers, by the names of the fields.
  (define (answer-request! engine session id given request)
    (once engine session request (lambda () (answer-now! engine session id given request))))
  (define (answer-now! engine session id given request)
    (define state (state-of engine session))
    (define (get name) (json-ref given name))
    (define (wrong what . irritants) (apply refuse 'out-of-date what irritants))
    (define asked
      (or (find (lambda (r) (string=? (asked-id r) id)) (append (state-requests state) (state-questions state)))
          (wrong "nothing to answer" id)))
    (define body (asked-body asked))
    (define stop? (equal? (get "value") "stop"))
    (define origin (or (get "origin") user-origin))
    (define (check-scope)
      (case (or (get "scope") "once")
        [("once") (void)]
        [("session") (unless (json-ref body "resources") (wrong "this can only be allowed once"))]
        [("always") (unless (json-ref body "proposed") (wrong "this cannot be allowed for always"))]
        [else (wrong "the scope of an answer is once, session or always, not" (get "scope"))]))
    ;; Before it is saved, as one that cannot be acted on was not given.
    (define (hear-hooks)
      (define question (object (field "id" id) body))
      (define answer (replace-fields given (field "origin" origin)))
      (through-hooks engine (registry-of engine state) 'answer (lambda () #f) #f
        (lambda (value) (list (view-of engine session state) question answer)) verdict?
        (lambda (said hook value next)
          (if (eq? (verdict-kind said) 'deny) (refuse 'refused (verdict-text said)) (next value)))
        (lambda (trouble hook value next) (refuse 'refused trouble))))
    (define (said-meanwhile?)
      (let ([said (assoc id (state-answers (state-of engine session)))]) (and said (equal? (json-ref (cdr said) "value") (get "value")))))
    (define (check-answers)
      (for-each
        (lambda (question)
          (let ([answer (json-ref (get "answers") (json-ref question "name"))])
            (unless (if (equal? (json-ref question "kind") "choices")
                        (and (vector? answer) (for-all string? (vector->list answer)))
                        (string? answer))
              (wrong "there is no answer to" (json-ref question "name")))))
        (items (json-ref body "questions"))))
    (cond
      [(json-ref body "questions") (check-answers)]
      [else
       (unless (member (get "value") '("allow" "deny" "stop"))
         (wrong "an approval is answered with allow, deny or stop, not" (get "value")))
       (when (and stop? (not (asked-call asked))) (wrong "there is no turn to stop"))
       (check-scope)])
    (hear-hooks)
    ;; A plugin that hears this answer can give the same to all that ask the
    ;; same, and so to this question before it is saved here.
    (guard (c [(and (session-error? c) (eq? (session-error-kind c) 'out-of-date) (get "value") (said-meanwhile?)) #f])
      (save-one! engine session "answer"
        (object (field "request" id) (optional "value" (get "value")) (optional "scope" (get "scope"))
          (optional "words" (get "words")) (optional "answers" (get "answers"))
          (if (equal? (get "scope") "session")
              (field "allowed"
                (filter (lambda (f) (member (car f) '("action" "resources" "patterns"))) body))
              '())
          (if stop? (field "messages" (ids-of (state-pending state))) '())
          (field "origin" origin))
        request)))

  ;; Of a user, or of the agent whose work it is: ORIGIN says. A question that
  ;; the work has for that agent is answered with it.
  (define (message-work! engine session name text origin request)
    (define sent-to
      (and request (find (lambda (child) (stored-request (from engine) child request)) (stored-children (from engine) session))))
    (once engine sent-to request (lambda () (message-now! engine session name text origin request))))
  (define (message-now! engine session name text origin request)
    (define w (or (find-work (state-of engine session) name) (no-such-work name)))
    (define child (or (work-session engine session w) (refuse 'out-of-date "this work takes no messages" name)))
    (define question
      (find (lambda (r) (equal? (json-ref (asked-body r) "to") "parent")) (state-requests (state-of engine child))))
    (if question
        (answer-request! engine child (asked-id question)
          (object (field "answers" (object (field "answer" text))) (field "origin" origin)) request)
        (post-message!
          ;; Nobody hears what its session says once the work has ended; and
          ;; what is told to end takes back only what had come before.
          (lambda (store child expected drafts)
            (define under-way (find-under-way engine session (work-call w)))
            (define (goes-on? state-of)
              (and (find-work (state-of session) name) (not (and under-way ((under-way-stopped? under-way))))))
            (or (save-while! store child expected drafts goes-on?) (no-such-work name)))
          engine child text origin (object (field "mode" "steer")) request)))
  (define (no-such-work name) (refuse 'out-of-date "no such work goes on" name))

  (define (change! engine session settings request)
    (define state (state-of engine session))
    (save-one! engine session "settings"
      (chosen (settings-to-save (registry-of engine state) settings (session-setting state "provider"))) request))

  ;; INSTRUCTIONS are what the summary is to look for, or #f.
  (define (ask-for-context! engine session how instructions request)
    (save-one! engine session "context-asked"
      (object (field "how" how) (optional "instructions" instructions)) request))

  ;; From here on, on this branch, the model is not shown these records.
  (define (hide! engine session ids request)
    (once engine session request
      (lambda ()
        (when (state-open? (state-of engine session)) (refuse-working session))
        (save-one! engine session "hidden" (object (field "records" (list->vector ids))) request))))

  (define (label-record! engine session id text request)
    (unless (stored-record (from engine) session id)
      (refuse 'out-of-date "there is no such record" id))
    (save-one! engine session "label" (object (field "on" id) (optional "text" text)) request))

  ;; FROM is the end that the client saw. It must still be the end, or a move
  ;; sent twice would leave what came between. SUMMARY is #f, #t, what the
  ;; summary is to look for, or as-set for what the session's settings say.
  ;; Gives now, after-summary or nowhere, and the
  ;; messages that the user chose to say again.
  (define (move-to! engine session to end asked-summary request)
    (define summary
      (if (eq? asked-summary 'as-set)
          (equal? (session-setting (state-of engine session) "branch-summary") "on")
          asked-summary))
    (define store (engine-store engine))
    (define place (place-of store session to))
    (define until (+ (monotonic-milliseconds) hooks-patience))
    (define (worth-a-summary? s)
      (let ([since (left-since store session (state-end s) (place-id place))])
        (exists
          (lambda (i)
            (and (> (item-n i) since) (memq (item-kind i) '(user news reply result left))))
          (state-items s))))
    (define (moved s)
      (draft "moved"
        (object (field "from" (state-end s))
          (optional "told" (told-at store session (place-branch place) #f))
          (field "waiting" (ids-of (state-pending s)))
          (field "running" (list->vector (map work-name (state-works s)))))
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

  ;; ALL? is whether to give also what is not of the conversation itself.
  (define (tree-of engine session all?)
    (let ([state (state-of engine session)])
      (let-values ([(nodes at) (tree-nodes (engine-store engine) session state all?)])
        (object (field "through" (state-n state)) (field "end" (state-end state))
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
