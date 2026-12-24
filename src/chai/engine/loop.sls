(library (chai engine loop)
  (export run-session!)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine apart) (chai engine live) (chai engine files) (chai engine settings)
    (chai engine state) (chai engine next-step) (chai engine store) (chai engine registry)
    (chai engine core) (chai engine prompt) (chai engine calls) (chai engine conversation)
    (chai engine tree))

  (define (run-session! engine run)
    (define session (run-session run))
    (define store (engine-store engine))
    (define (leaving?) (not (eq? (engine-stage engine) 'running)))
    (let loop ()
      (let* ([version (version-of engine session)] [state (state-of engine session)])
        (define (nothing-new?) (= version (version-of engine session)))
        (when (run-failure run) (raise (run-failure run)))
        (keep-time! engine run state)
        (unless (leaving?)
          (cond
            [(take-steps! engine run state (next-step state)) (loop)]
            [(leave! engine run nothing-new?) (void)]
            [else
             (wait-store! store
               (lambda () (or (leaving?) (not (= version (session-version store session))))))
             (loop)])))))

  ;; Has the turn end when its time is up, whatever it does then.
  (define (keep-time! engine run state)
    (define session (run-session run))
    (define store (engine-store engine))
    (define turn (state-turn state))
    (define (over? s)
      (or (not (eq? (engine-stage engine) 'running)) (not (= (state-turn s) turn)) (not (state-open? s))
          (state-cancelled? s)))
    (define (left s) (let ([deadline (state-deadline s)]) (and deadline (- (* 1000 deadline) (milliseconds-now)))))
    (define (cut-off s)
      (and (not (over? s)) (left s) (<= (left s) 0)
           (list
             (draft "cancel"
               (object (field "turn" turn) (field "messages" '#())
                 (field "limit" (format "the turn reached its limit of ~a minutes" (state-setting s "minutes"))))))))
    (define (keep)
      (let ([version (version-of engine session)] [s (state-of engine session)])
        (unless (over? s)
          (let ([ms (left s)])
            (if (and ms (<= ms 0))
                (guard (c [(disk-trouble? c) (pause! 1000)]) (stop-turn! engine session cut-off))
                (wait-store! store
                  (lambda ()
                    (or (not (eq? (engine-stage engine) 'running)) (not (= version (session-version store session)))))
                  ms)))
          (keep))))
    (when (and (state-setting state "minutes") (state-open? state) (not (eqv? (run-timed run) turn)))
      (run-timed-set! run turn)
      (start-thread keep (lambda (c) (when (and c (not (session-gone? c))) (report session c))))))

  ;; True when something was done, so that there may be more to do.
  (define (take-steps! engine run state steps)
    (fold-left (lambda (acted? step) (or (take-step! engine run state step) acted?)) #f steps))

  (define (take-step! engine run state step)
    (define session (run-session run))
    (define n (state-n state))
    (define (due? when) (not (wait-until! engine session when)))
    (apply
      (case (car step)
        [(idle) (lambda () #f)]
        [(open-context) (lambda (why) (open-context! engine session state why #f) #t)]
        [(ask)
         (lambda (takes news at)
           (when (due? at)
             (unless (take-configuration! engine session state) (ask-model! engine run)))
           #t)]
        [(summarize) (lambda (at) (when (due? at) (summarize! engine run state)) #t)]
        [(summarize-branch) (lambda (at) (when (due? at) (summarize-branch! engine run state)) #t)]
        [(cut-vendor-data) (lambda () (engine-save! engine session n (draft "vendor-data-cut" '())) #t)]
        [(check start settle) (lambda (call) (start-call! engine session state call (car step)) #f)]
        [(cancel)
         (lambda (call)
           (start-call! engine session state call 'settle)
           (cancel-call! engine session call)
           #f)]
        [(finish)
         (lambda (call outcome text)
           (finish-call! engine session call (make-outcome (string->symbol outcome) text) '())
           #t)]
        [(end-turn) (lambda (reason message) (end-turn! engine session state reason message) #t)])
      (cdr step)))

  ;; The first thing that a hook of POINT says and that is VALID?, or #f. One
  ;; that goes wrong has nothing to refuse or to withhold here, so its user is
  ;; told, and it is passed over.
  (define (first-said engine session registry point stop? arguments valid? use)
    (through-hooks engine registry point stop? #f (lambda (value) arguments) valid?
      (lambda (said hook value next) (use said hook))
      (lambda (trouble hook value next)
        (tell-of-hook! engine session hook trouble)
        (next #f))))
  (define (tell-of-hook! engine session hook trouble)
    (engine-save! engine session #f
      (draft "notice" (object (field "text" trouble) (field "level" "warning") (field "from" (plugin-name (hook-home hook)))))))
  (define (cancelled-now? engine session) (lambda () (state-cancelled? (state-of engine session))))

  ;; (HOOK . WORDS) of the first that wants the turn to go on, or #f.
  (define (words-to-go-on engine session state)
    (first-said engine session (registry-of engine state) 'turn-end (lambda () #f)
      (list (view-of engine session state)) string? (lambda (said hook) (cons hook said))))

  (define (end-turn! engine session state reason message)
    (define going-on (and (string=? reason "done") (words-to-go-on engine session state)))
    ;; A hook that was passed over has left a record since STATE.
    (define now (state-of engine session))
    (when (equal? (next-step now) (next-step state))
      (engine-save! engine session (state-n now)
        (if going-on
            (draft "user-message"
              (object (field "parts" (vector (object (field "type" "text") (field "text" (cdr going-on)))))
                (field "mode" "steer")
                (field "origin" (object (field "kind" "plugin") (field "name" (plugin-name (hook-home (car going-on))))))))
            (draft "turn-ended"
              (object (field "turn" (state-turn now)) (field "reason" reason) (optional "message" message)
                (optional "purpose" (and (state-moving now) "branch-summary"))
                (field "waiting" (ids-of (state-pending now))) (field "running" (running-names now))))))))

  (define (running-names state) (list->vector (map work-name (state-works state))))

  ;; Waits until WHEN has come, or something else has. False when it has
  ;; come.
  (define (wait-until! engine session when)
    (define store (engine-store engine))
    (define left (if when (- when (milliseconds-now)) 0))
    (and (> left 0)
         (let ([version (version-of engine session)])
           (wait-store! store
             (lambda ()
               (or (not (eq? (engine-stage engine) 'running))
                   (not (= version (session-version store session)))))
             left)
           #t)))

  ;; A session keeps the configuration that it first asked a model with, but
  ;; one that had no model yet takes the one that has. False when there is
  ;; nothing to take.
  (define (take-configuration! engine session state)
    (define registry (registry-of engine state))
    (define configured (default-settings registry))
    (define (new? name) (and (not (state-setting state name)) (json-ref configured name)))
    (and (if (null? (state-configured state)) (pair? configured) (or (new? "provider") (new? "model")))
         (begin
           (engine-save! engine session (state-n state)
             (draft "settings"
               (object (field "layer" "configured") (field "settings" (settings-to-save registry configured #f)))))
           #t)))

  ;; SUMMARY is what a compaction adds to the record, or #f. False when
  ;; something came between.
  (define (open-context! engine session state why summary)
    (define old (state-context state))
    (or (and (not old) (take-configuration! engine session state))
        (let-values ([(sections problems) (prompt-sections engine session state)])
          (engine-save! engine session (state-n state)
            (draft "context-opened"
              (object (field "why" why)
                (field "sections"
                  (list->vector
                    (map (lambda (section) (object (field "name" (car section)) (field "text" (cdr section))))
                         sections)))
                (field "tools" (list->vector (offered-tools engine session state)))
                (optional "effort" (state-setting state "effort"))
                (optional "agent" (state-agent-mark state)) (optional "running" (works-text state))
                (or summary (optional "summary" (and old (context-summary old))))
                (if (null? problems) '() (field "problems" (list->vector problems)))))))))

  (define (tool-difference engine session state)
    (let* ([now (current-tools state)] [wanted (offered-tools engine session state)]
           [added (remp (lambda (t) (equal? t (tool-named (json-ref t "name") now))) wanted)]
           [removed (remp (lambda (name) (tool-named name wanted))
                      (map (lambda (t) (json-ref t "name")) now))])
      (and (or (pair? added) (pair? removed))
           (object (field "added" (list->vector added)) (field "removed" (list->vector removed))))))

  ;; What came of a request. failure is a JSON object, or #f for a good reply;
  ;; retry-in is in milliseconds, or #f for no other try.
  (define-record-type answer (nongenerative) (sealed #t) (fields reply failure retry-in))

  (define (failed-answer kind message)
    (make-answer #f (object (field "kind" kind) (field "message" message)) #f))

  (define most-tries 4)

  (define (blank? text) (for-all char-whitespace? (string->list text)))

  ;; TRIES counts this one.
  (define (judged reply tries)
    (define failure (json-ref (message->json reply) "failure"))
    (cond
      [(eq? (reply-stop reply) 'cancelled)
       (make-answer reply
         (object (field "kind" "cancelled") (field "message" "the turn was stopped")) #f)]
      [(or failure (memq (reply-stop reply) '(failed refusal)))
       (make-answer reply
         (or failure
             (object (field "kind" "provider")
               (field "message" "the provider said that it failed, and not how")))
         (retry-delay reply tries))]
      ;; The vendor is well, so there is nothing to wait for.
      [(and (eq? (reply-stop reply) 'end) (blank? (reply-text reply)))
       (make-answer reply
         (object (field "kind" "empty") (field "message" "the model gave an empty reply"))
         (and (< tries most-tries) 0))]
      [else (make-answer reply #f #f)]))

  (define cancel-grace 5000)

  (define (setting state name) (state-setting state name))

  (define (window-of registry provider model)
    (let* ([provider (and provider (find-provider registry provider))]
           [model (and provider model (find-model provider model))])
      (and model (model-window model))))

  (define (model-started engine state purpose takes model)
    (define provider (setting state "provider"))
    (define own (turn-settings state))
    (draft "model-started"
      (object (field "purpose" purpose) (field "takes" (list->vector takes))
        (field "attempt" (+ 1 (state-tries state))) (optional "provider" provider) (optional "model" model)
        (optional "effort" (setting state "effort")) (optional "agent" (state-agent-mark state))
        (optional "window" (window-of (registry-of engine state) provider model))
        (if (null? own) '() (field "settings" own)))))

  ;; Always gives an answer, whatever the provider does. ASKED is the id of
  ;; the model-started, and STATE the one just before it, whose settings it
  ;; names. OPTIONS are those of a hook, by name.
  (define (answer-from-model engine run state asked model system tools effort messages options)
    (define session (run-session run))
    (define name (setting state "provider"))
    (define provider (find-provider (registry-of engine state) name))
    (define (option name default)
      (cond [(assq name options) => cdr] [else default]))
    (define canceller (make-canceller))
    (define cancelled-at #f)
    (define (cancelled?) (state-cancelled? (state-of engine session)))
    (define (show! event kind name text)
      (live-append! (engine-live engine) session (format "~a.~a" asked (event-index event)) kind name
        asked text)
      (touch! (engine-store engine) session))
    (define (on-event event)
      (cond
        [(text-delta? event) (show! event 'text #f (delta-text event))]
        [(reasoning-delta? event) (show! event 'reasoning #f (delta-text event))]
        [(and (part-start? event) (tool-call? (event-part event)))
         (show! event 'tool-call (tool-call-name (event-part event)) "")]
        [(arguments-delta? event)
         (show! event 'tool-call (tool-call-name (event-part event)) (delta-text event))]))
    (define (given-up?)
      (and (cancelled?)
           (begin
             (unless cancelled-at (set! cancelled-at (monotonic-milliseconds)))
             (> (- (monotonic-milliseconds) cancelled-at) cancel-grace))))
    (define (ask)
      (complete provider model messages
        (completion-options [system system] [tools tools] [effort (and effort (string->symbol effort))]
          [max-output (option 'max-output (setting state "max-output"))]
          [cache (option 'cache (cache-of (setting state "cache")))] [extra (option 'extra '())]
          [session session] [on-event on-event]
          [canceller canceller])))
    (cond
      [(not provider)
       (failed-answer "provider"
         (if name (format "there is no provider named ~s" name) "no provider is set"))]
      [(not model) (failed-answer "provider" "no model is set")]
      [else
       (keep-time! engine run (state-of engine session))
       (run-canceller-set! run canceller)
       ;; It may have come before there was a canceller to tell.
       (when (or (cancelled?) (eq? (engine-stage engine) 'stopped)) (cancel! canceller))
       (let ([result (run-apart #f given-up? ask)])
         (run-canceller-set! run #f)
         (case (ending-how result)
           [(returned) (judged (ending-value result) (+ 1 (state-tries state)))]
           [(raised) (failed-answer "provider" (condition-text (ending-value result)))]
           [else (failed-answer "cancelled" "the turn was stopped")]))]))

  (define (cache-of name)
    (cond [(equal? name "off") #f] [(equal? name "long") 'long] [else #t]))

  (define (forget-live! engine session asked)
    (live-remove! (engine-live engine) session (lambda (p) (equal? (piece-asked p) asked)))
    (touch! (engine-store engine) session))

  ;; What the first hook that has a say wants of a failure: an alist of wait,
  ;; in milliseconds, and settings for the rest of the turn; or #f.
  (define (advice engine session failure)
    (define state (state-of engine session))
    (define registry (registry-of engine state))
    (first-said engine session registry 'retry (cancelled-now? engine session)
      (list (view-of engine session state) failure (state-tries state))
      (lambda (said) (advice? registry said)) (lambda (said hook) said)))
  (define (advice? registry said)
    (and (pair? said) (list? said) (for-all pair? said)
         (let ([wait (assq 'wait said)] [settings (assq 'settings said)])
           (and wait (real? (cdr wait)) (>= (cdr wait) 0)
                (or (not settings)
                    (let ([json (settings->json (cdr settings))])
                      (and json (not (wrong-settings registry json)))))))))

  (define (abandon! engine session asked answer)
    (define reply (answer-reply answer))
    (define failure (answer-failure answer))
    (define advised
      (and (not (equal? (json-ref failure "kind") "cancelled")) (advice engine session failure)))
    (define wait (if advised (cdr (assq 'wait advised)) (answer-retry-in answer)))
    (engine-save! engine session #f
      (draft "message-abandoned"
        (object (field "asked" asked) (field "purpose" (state-asking (state-of engine session)))
          (optional "reply"
            (and reply (or (pair? (reply-parts reply)) (reply-usage reply)) (message->json reply)))
          (field "failure" failure)
          (optional "retry-at" (and wait (+ (milliseconds-now) (exact (ceiling wait)))))
          (optional "settings"
            (cond
              [(and advised (assq 'settings advised)) => (lambda (s) (settings->json (cdr s)))]
              [else #f])))))
    (forget-live! engine session asked))

  ;; Whether what the model said should be left for the next engine to ask for
  ;; again: this one ends, and cut it short.
  (define (cut-by-leaving? engine answer)
    (and (answer-failure answer) (eq? (engine-stage engine) 'stopped)))

  ;; What the hooks add to a request: an alist of tell, a text for the model,
  ;; max-output, cache and extra; or, when one goes wrong or denies it, why.
  (define (added-by-hooks engine session state)
    (define names '(tell max-output cache extra))
    (define (addition? x)
      (and (list? x)
           (for-all
             (lambda (e)
               (and (pair? e) (memq (car e) names) (or (not (eq? (car e) 'tell)) (string? (cdr e)))))
             x)))
    (define added
      (through-hooks engine (registry-of engine state) 'request (lambda () #f) '()
        (lambda (added) (list (view-of engine session state)))
        (lambda (said) (or (string? said) (denial? said) (addition? said)))
        (lambda (said hook added next)
          (cond
            [(string? said) (next (cons (cons 'tell said) added))]
            [(verdict? said) (verdict-text said)]
            [else (next (append (reverse said) added))]))
        (lambda (trouble hook added next) trouble)))
    (if (string? added) added (reverse added)))

  ;; What the model is to be told since the session has another agent than the
  ;; one it knows, or other words of its own: drafts; or #f when only a new
  ;; context can say it, as an agent whose text stands in place of the prompt
  ;; takes away what was sent.
  (define (told-of-agent engine session s)
    (define (replaces? agent) (equal? (json-ref (or agent '()) "prompt") "replace"))
    (define (agent-of mark)
      (and mark (json-ref (record-body (engine-store engine) session (json-ref mark "set")) "settings" "agent")))
    (cond
      [(state-borrowed? s) '()]
      [(equal? (state-agent-told s) (state-agent-mark s))
       (let ([added (setting s "prompt")])
         (changes->drafts
           (filter (lambda (section) (string=? (car section) "added")) (state-sections s))
           (if added (list (cons "added" added)) '())))]
      [(or (replaces? (state-agent s)) (replaces? (agent-of (state-agent-told s)))) #f]
      [else
       (let-values ([(sections problems) (prompt-sections engine session s)])
         (changes->drafts (state-sections s) sections))]))
  (define (changes->drafts told wanted)
    (map (lambda (body) (draft "instruction" body)) (section-changes told wanted)))

  (define (news->draft engine session news)
    (define record (record-body (engine-store engine) session (news-id news)))
    (define (still-asked?)
      (let ([w (find-work (state-of engine session) (news-work news))])
        (and w (work-child w)
             (exists (lambda (r) (equal? (asked-id r) (json-ref record "request")))
               (state-requests (state-of engine (work-child w)))))))
    (define parts (news-parts news record (and (not (eq? (news-about news) 'ended)) (not (still-asked?)))))
    (draft "work-told"
      (object (field "work" (news-work news)) (field "news" (news-id news)) (field "parts" parts)) #f
      (files-named parts)))

  (define (ask-model! engine run)
    (define session (run-session run))
    (define added (added-by-hooks engine session (state-of engine session)))
    (define trouble (and (string? added) added))
    ;; A hook may have saved something, and the user may have spoken, so what
    ;; to ask is worked out again.
    (let loop ()
      (let*-values ([(s) (state-of engine session)]
                    [(step) (assq 'ask (next-step s))]
                    [(takes news at) (if step (apply values (cdr step)) (values '() '() #f))]
                    [(effort) (setting s "effort")]
                    [(difference) (and (not (state-borrowed? s)) (tool-difference engine session s))]
                    [(told) (and step (told-of-agent engine session s))])
        (cond
          [(not step) (void)]
          [(not told) (open-context! engine session s "agent" #f)]
          ;; A model can be told of another effort, but not of none.
          [(and (state-effort s) (not effort))
           (open-context! engine session s "effort" #f)]
          [(apply engine-save! engine session (state-n s)
             (append
               (if difference (list (draft "tools-changed" difference)) '())
               (if (equal? effort (state-effort s))
                   '()
                   (list (draft "effort-changed" (object (field "effort" effort)))))
               told
               (if trouble
                   '()
                   (map (lambda (a) (draft "instruction" (object (field "text" (cdr a)))))
                        (filter (lambda (a) (eq? (car a) 'tell)) added)))
               (map (lambda (news) (news->draft engine session news)) news)
               (list (model-started engine s "reply" takes (setting s "model")))))
           => (lambda (saved)
                (reply! engine run s (cdar (reverse saved)) trouble (if trouble '() added)))]
          [else (loop)]))))

  ;; S is the state just before the request ASKED.
  (define (reply! engine run s asked trouble options)
    (define session (run-session run))
    (define now (state-of engine session))
    (define context (state-context now))
    (define answer
      (if trouble
          (failed-answer "hook" trouble)
          (answer-from-model engine run s asked (setting s "model") (context-system context)
            (map json->tool (context-tools context)) (context-effort context)
            (conversation (engine-folder engine) now) options)))
    (cond
      [(cut-by-leaving? engine answer) (void)]
      [(answer-failure answer) (abandon! engine session asked answer)]
      [else
       (engine-save! engine session #f
         (draft "message"
           (object (field "asked" asked) (field "reply" (message->json (answer-reply answer))))))
       (forget-live! engine session asked)]))

  ;; What the hooks want done for the summary that ASKED is about: a refusal, #f
  ;; when none has a say, or an alist of ask, the system's words and the user's
  ;; for a model, or text, the summary itself; and for a compaction of kept,
  ;; one of PLACES, which is #f for a branch. Of several the last counts.
  (define (summary-by-hooks engine session state asked places)
    (define (words? x) (and (string? x) (not (blank? x))))
    (define (summary? x)
      (and (list? x) (for-all (lambda (e) (and (pair? e) (memq (car e) '(ask text kept)))) x)
           (let ([ask (assq 'ask x)] [text (assq 'text x)] [kept (assq 'kept x)])
             (and (if text (and (not ask) (words? (cdr text))) (and ask (list? ask) (= (length ask) 3) (for-all words? (cdr ask))))
                  (if places (and kept (member (cdr kept) places)) (not kept))))))
    (through-hooks engine (registry-of engine state) 'summary (cancelled-now? engine session) #f
      (lambda (so-far) (list (view-of engine session state) asked)) (lambda (said) (or (denial? said) (summary? said)))
      (lambda (said hook so-far next) (if (denial? said) said (next said)))
      (lambda (trouble hook so-far next)
        (tell-of-hook! engine session hook trouble)
        (next so-far))))

  ;; PURPOSE is that of the request. FROM is the number after which the records
  ;; are to be summarised, or #f for all, and WORDS are what the user wants of
  ;; it, or #f. USE! gets the id of the request, or #f when a hook gave the
  ;; summary, and the fields that a record says it with.
  (define (ask-for-summary! engine run state purpose from words use!)
    (define session (run-session run))
    (define compaction? (string=? purpose "summary"))
    (define model (or (and compaction? (setting state "compaction-model")) (setting state "model")))
    (define given
      (let-values ([(earlier items) (to-summarise (engine-folder engine) state from)])
        (summary-by-hooks engine session state
          (list (cons 'why (if compaction? 'compaction 'branch)) (cons 'words words) (cons 'earlier earlier) (cons 'items items))
          (and compaction? (places-to-keep-from state)))))
    (define (part name) (and (pair? given) (let ([entry (assq name given)]) (and entry (cdr entry)))))
    (define (use-with-kept! asked fields) (use! asked (object fields (optional "kept" (part 'kept)))))
    (define (judged-summary answer)
      (define reply (answer-reply answer))
      (if (and (not (answer-failure answer)) (not (eq? (reply-stop reply) 'end)))
          (make-answer reply
            (object (field "kind" "summary")
              (field "message"
                (if (eq? (reply-stop reply) 'length)
                    "the summary was cut at the output limit"
                    "the model called a tool instead of writing a summary")))
            #f)
          answer))
    (if (part 'text)
        (use-with-kept! #f (field "summary" (part 'text)))
        ;; A hook that was passed over has left a record since STATE.
        (let* ([now (state-of engine session)]
               [saved
                (and (equal? (map car (next-step now)) (map car (next-step state)))
                     (engine-save! engine session (state-n now)
                       (model-started engine now purpose '() model)))])
          (when saved
            (let* ([asked (cdar saved)]
                   [answer
                    (cond
                      [(denial? given) (failed-answer "hook" (verdict-text given))]
                      [(not given) (failed-answer "hook" "no plugin says how to summarise")]
                      [else
                       (judged-summary
                         (answer-from-model engine run state asked model (list (car (part 'ask))) '()
                           (setting state "effort") (list (user-message (cadr (part 'ask)))) '()))])])
              (cond
                [(cut-by-leaving? engine answer) (void)]
                [(answer-failure answer) (abandon! engine session asked answer)]
                [else
                 (use-with-kept! asked (summary-fields asked (answer-reply answer)))
                 (forget-live! engine session asked)]))))))

  (define (summary-fields asked reply)
    (let ([json (message->json reply)])
      (object (field "summary" (reply-text reply)) (field "asked" asked)
        (optional "usage" (json-ref json "usage")) (optional "cost" (json-ref json "cost")))))

  (define (summarize! engine run state)
    (define session (run-session run))
    (ask-for-summary! engine run state "summary" #f (or (state-words state) (setting state "compaction-instructions"))
      (lambda (asked fields)
        (let loop ()
          (let ([s (state-of engine session)])
            (unless (open-context! engine session s "compaction" fields) (loop)))))))

  (define (summarize-branch! engine run state)
    (define session (run-session run))
    (define store (engine-store engine))
    (define to (json-ref (state-moving state) "to"))
    (define since (left-since store session (state-end state) to))
    (ask-for-summary! engine run state "branch-summary" since (json-ref (state-moving state) "instructions")
      (lambda (asked fields)
        (define there (branch-at store session to))
        (unless
          (or
            (save-when-patiently! store session
              (lambda (s)
                (and (state-moving s) (not (state-cancelled? s))
                     (list
                       (draft "moved"
                         ;; Asked anew when a record came first, as work that
                         ;; no call began can be saved at any time.
                         (object (field "from" (state-end s))
                           (field "told" (told-at store session there (json-ref fields "summary")))
                           (field "waiting" (ids-of (state-pending s))) (field "running" (running-names s)) fields)))))
              there)
            (not asked))
          (abandon! engine session asked
            (make-answer #f
              (object (field "kind" "cancelled") (field "message" "the user stopped the move"))
              #f)))))))
