(library (chai engine loop)
  (export run-session!)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine errors) (chai engine system) (chai engine apart)
    (chai engine live) (chai engine state) (chai engine store) (chai engine registry) (chai engine core) (chai engine calls)
    (chai engine conversation) (chai engine tree))

  (define (run-session! engine run)
    (define session (run-session run))
    (define store (engine-store engine))
    (define (leaving?) (not (eq? (engine-stage engine) 'running)))
    (let loop ()
      (let* ([version (version-of engine session)] [state (state-of engine session)])
        (define (nothing-new?) (= version (version-of engine session)))
        (when (run-failure run) (raise (run-failure run)))
        (unless (leaving?)
          (cond
            [(take-steps! engine run state (next-step state)) (loop)]
            [(leave! engine run nothing-new?) (void)]
            [else
             (wait-store! store
               (lambda () (or (leaving?) (not (= version (session-version store session))))))
             (loop)])))))

  ;; True when something was done, so that there may be more to do.
  (define (take-steps! engine run state steps)
    (fold-left (lambda (acted? step) (or (take-step! engine run state step) acted?)) #f steps))

  (define (take-step! engine run state step)
    (define session (run-session run))
    (define n (state-n state))
    (define (due? when) (not (wait-until! engine session when)))
    (case (car step)
      [(idle) #f]
      [(open-context) (open-context! engine session state (cadr step) #f) #t]
      [(ask) (when (due? (caddr step)) (ask-model! engine run)) #t]
      [(summarize) (when (due? (cadr step)) (summarize! engine run state)) #t]
      [(summarize-branch) (when (due? (cadr step)) (summarize-branch! engine run state)) #t]
      [(cut-vendor-data) (engine-save! engine session n (draft "vendor-data-cut" '())) #t]
      [(check start settle) (start-call! engine session state (cadr step) (car step)) #f]
      [(cancel)
       (start-call! engine session state (cadr step) 'settle)
       (cancel-call! engine session (cadr step))
       #f]
      [(finish)
       (finish-call! engine session (cadr step)
         (make-outcome (string->symbol (caddr step)) (cadddr step)))
       #t]
      [(end-turn) (end-turn! engine session state (cadr step) (caddr step)) #t]))

  (define (end-turn! engine session state reason message)
    (when (engine-save! engine session (state-n state)
            (draft "turn-ended"
              (object (field "turn" (state-turn state)) (field "reason" reason)
                (optional "message" message) (field "waiting" (waiting-ids state)))))
      (for-each
        (lambda (hook)
          (let ([result (run-apart (hook-limit) (lambda () #f)
                          (lambda ()
                            ((cdr hook) (view-of engine session state) (string->symbol reason))))])
            (unless (eq? (car result) 'returned)
              (report session (hook-trouble (car hook) result)))))
        (registered-hooks (engine-registry engine) 'turn-ended))))

  (define (waiting-ids state) (list->vector (map pending-id (state-pending state))))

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

  (define (system-prompt engine session state)
    (let loop ([sections (prompt-sections (engine-registry engine))] [texts '()] [problems '()])
      (if (null? sections)
          (values (reverse texts) (reverse problems))
          (let* ([section (car sections)]
                 [result (run-apart (hook-limit) (lambda () #f)
                           (lambda () ((cdr section) (view-of engine session state))))]
                 [said (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(string? said) (loop (cdr sections) (cons said texts) problems)]
              [(and (not said) (eq? (car result) 'returned)) (loop (cdr sections) texts problems)]
              [else
               (loop (cdr sections) texts (cons (hook-trouble (car section) result) problems))])))))

  ;; SUMMARY is what a compaction adds to the record, or #f. False when
  ;; something came between.
  (define (open-context! engine session state why summary)
    (define old (state-context state))
    ;; A session gets the defaults of the day when it first asks a model.
    (define missing
      (if old
          '()
          (without-fields (default-settings (engine-registry engine))
            (map car (state-settings state)))))
    (let-values ([(system problems) (system-prompt engine session state)])
      (let ([settings (replace-fields missing (state-settings state))])
        (apply engine-save! engine session (state-n state)
          (append
            (if (null? missing) '() (list (draft "settings" missing)))
            (list
              (draft "context-opened"
                (object (field "why" why) (field "system" (list->vector system))
                  (field "tools" (list->vector (offered-tools engine state)))
                  (optional "effort" (json-ref settings "effort"))
                  (or summary (optional "summary" (and old (context-summary old))))
                  (if (null? problems) '() (field "problems" (list->vector problems)))))))))))

  (define (tool-difference engine state)
    (let* ([now (current-tools state)] [wanted (offered-tools engine state)]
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
         (object (field "kind" "cancelled") (field "message" "the user stopped the turn")) #f)]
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

  (define (model-started state purpose takes)
    (draft "model-started"
      (object (field "purpose" purpose) (field "takes" (list->vector takes))
        (field "attempt" (+ 1 (state-tries state)))
        (optional "provider" (setting state "provider")) (optional "model" (setting state "model"))
        (optional "effort" (setting state "effort")))))

  ;; Always gives an answer, whatever the provider does. ASKED is the id of
  ;; the model-started, and STATE the one just before it, whose settings it
  ;; names.
  (define (answer-from-model engine run state asked system tools effort messages)
    (define session (run-session run))
    (define name (setting state "provider"))
    (define provider (find-provider (engine-registry engine) name))
    (define model (setting state "model"))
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
          [max-output (setting state "max-output")] [session session] [on-event on-event]
          [canceller canceller])))
    (cond
      [(not provider)
       (failed-answer "provider"
         (if name (format "there is no provider named ~s" name) "no provider is set"))]
      [(not model) (failed-answer "provider" "no model is set")]
      [else
       (run-canceller-set! run canceller)
       ;; It may have come before there was a canceller to tell.
       (when (or (cancelled?) (eq? (engine-stage engine) 'stopped)) (cancel! canceller))
       (let ([result (run-apart #f given-up? ask)])
         (run-canceller-set! run #f)
         (case (car result)
           [(returned) (judged (cadr result) (+ 1 (state-tries state)))]
           [(raised) (failed-answer "provider" (condition-text (cadr result)))]
           [else (failed-answer "cancelled" "the user stopped the turn")]))]))

  (define (forget-live! engine session asked)
    (live-remove! (engine-live engine) session (lambda (p) (equal? (piece-asked p) asked)))
    (touch! (engine-store engine) session))

  (define (abandon! engine session asked answer)
    (define reply (answer-reply answer))
    (engine-save! engine session #f
      (draft "message-abandoned"
        (object (field "asked" asked)
          (optional "reply"
            (and reply (or (pair? (reply-parts reply)) (reply-usage reply)) (message->json reply)))
          (field "failure" (answer-failure answer))
          (optional "retry-at"
            (and (answer-retry-in answer) (+ (milliseconds-now) (answer-retry-in answer)))))))
    (forget-live! engine session asked))

  ;; Whether what the model said should be left for the next engine to ask for
  ;; again: this one ends, and cut it short.
  (define (cut-by-leaving? engine answer)
    (and (answer-failure answer) (eq? (engine-stage engine) 'stopped)))

  (define (told-by-hooks engine session state)
    (let loop ([hooks (registered-hooks (engine-registry engine) 'before-request)] [told '()])
      (if (null? hooks)
          (reverse told)
          (let* ([result (run-apart (hook-limit) (lambda () #f)
                           (lambda () ((cdar hooks) (view-of engine session state))))]
                 [said (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(string? said) (loop (cdr hooks) (cons said told))]
              [(and (not said) (eq? (car result) 'returned)) (loop (cdr hooks) told)]
              [else (hook-trouble (caar hooks) result)])))))

  (define (ask-model! engine run)
    (define session (run-session run))
    (define told (told-by-hooks engine session (state-of engine session)))
    (define trouble (and (string? told) told))
    ;; A hook may have saved something, and the user may have spoken, so what
    ;; to ask is worked out again.
    (let loop ()
      (let* ([s (state-of engine session)] [step (assq 'ask (next-step s))]
             [effort (setting s "effort")] [difference (tool-difference engine s)])
        (cond
          [(not step) (void)]
          ;; A model can be told of another effort, but not of none.
          [(and (state-effort s) (not effort))
           (open-context! engine session s "effort" #f)]
          [(apply engine-save! engine session (state-n s)
             (append
               (if difference (list (draft "tools-changed" difference)) '())
               (if (equal? effort (state-effort s))
                   '()
                   (list (draft "effort-changed" (object (field "effort" effort)))))
               (if trouble
                   '()
                   (map (lambda (text) (draft "instruction" (object (field "text" text)))) told))
               (list (model-started s "reply" (cadr step)))))
           => (lambda (saved)
                (reply! engine run s (cdar (reverse saved)) trouble))]
          [else (loop)]))))

  ;; S is the state just before the request ASKED.
  (define (reply! engine run s asked trouble)
    (define session (run-session run))
    (define now (state-of engine session))
    (define context (state-context now))
    (define answer
      (if trouble
          (failed-answer "hook" trouble)
          (answer-from-model engine run s asked (items (context-system context))
            (map json->tool (context-tools context)) (context-effort context)
            (conversation (engine-folder engine) now #f #f))))
    (cond
      [(cut-by-leaving? engine answer) (void)]
      [(answer-failure answer) (abandon! engine session asked answer)]
      [else
       (engine-save! engine session #f
         (draft "message"
           (object (field "asked" asked) (field "reply" (message->json (answer-reply answer))))))
       (forget-live! engine session asked)]))

  (define (ask-for-summary! engine run state purpose text use!)
    (define session (run-session run))
    (define saved (engine-save! engine session (state-n state) (model-started state purpose '())))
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
    (when saved
      (let* ([asked (cdar saved)]
             [answer
              (judged-summary
                (answer-from-model engine run state asked (list summary-system) '()
                  (setting state "effort") (list (user-message text))))])
        (cond
          [(cut-by-leaving? engine answer) (void)]
          [(answer-failure answer) (abandon! engine session asked answer)]
          [else (use! asked (answer-reply answer)) (forget-live! engine session asked)]))))

  (define (summary-fields asked reply)
    (let ([json (message->json reply)])
      (object (field "summary" (reply-text reply)) (field "asked" asked)
        (optional "usage" (json-ref json "usage")) (optional "cost" (json-ref json "cost")))))

  (define (paragraphs . texts)
    (let loop ([rest (filter values texts)])
      (cond
        [(null? rest) ""]
        [(null? (cdr rest)) (car rest)]
        [else (string-append (car rest) "\n\n" (loop (cdr rest)))])))

  (define (summarize! engine run state)
    (define session (run-session run))
    (define point (compaction-point state))
    (ask-for-summary! engine run state "summary"
      (paragraphs summary-request
        (transcript (conversation (engine-folder engine) state #f (item-n point))))
      (lambda (asked reply)
        (define added (object (summary-fields asked reply) (field "kept" (item-id point))))
        (let loop ()
          (let ([s (state-of engine session)])
            (unless (open-context! engine session s "compaction" added) (loop)))))))

  (define (summarize-branch! engine run state)
    (define session (run-session run))
    (define store (engine-store engine))
    (define to (json-ref (state-moving state) "to"))
    (define since (left-since store session (state-end state) to))
    (ask-for-summary! engine run state "branch-summary"
      (paragraphs branch-summary-request (json-ref (state-moving state) "instructions")
        (transcript (conversation (engine-folder engine) state since #f)))
      (lambda (asked reply)
        (define there (branch-at store session to))
        (define told (told-at store session there (reply-text reply)))
        (unless
          (save-when-patiently! store session
            (lambda (s)
              (and (state-moving s) (not (state-cancelled? s))
                   (list
                     (draft "moved"
                       (object (field "from" (state-end s)) (field "told" told)
                         (field "waiting" (waiting-ids s)) (summary-fields asked reply))))))
            there)
          (abandon! engine session asked
            (make-answer reply
              (object (field "kind" "cancelled") (field "message" "the user stopped the move"))
              #f)))))))
