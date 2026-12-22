;;; What a session's own thread does: whatever its state says comes next.
(library (agent loop)
  (export run-session!)
  (import (chezscheme) (json) (ai) (agent json) (agent errors) (agent system) (agent apart)
    (agent live) (agent state) (agent store) (agent registry) (agent engine) (agent calls)
    (agent conversation) (agent tree))

  (define (run-session! agent run)
    (define session (run-session run))
    (define store (agent-store agent))
    (define (leaving?) (not (eq? (agent-stage agent) 'running)))
    (let loop ()
      (let* ([version (version-of agent session)] [state (state-of agent session)])
        (define (nothing-new?) (= version (version-of agent session)))
        (unless (leaving?)
          (cond
            [(take-steps! agent run state (next-step state)) (loop)]
            [(leave! agent run nothing-new?) (void)]
            [else
             (wait-store! store
               (lambda () (or (leaving?) (not (= version (session-version store session))))))
             (loop)])))))

  ;; True when something was done, so that there may be more to do.
  (define (take-steps! agent run state steps)
    (fold-left (lambda (acted? step) (or (take-step! agent run state step) acted?)) #f steps))

  (define (take-step! agent run state step)
    (define session (run-session run))
    (define n (state-n state))
    (define (due? when) (not (wait-until! agent session when)))
    (case (car step)
      [(idle) #f]
      [(open-context) (open-context! agent session state (cadr step) #f) #t]
      [(ask) (when (due? (caddr step)) (ask-model! agent run)) #t]
      [(summarize) (when (due? (cadr step)) (summarize! agent run state)) #t]
      [(summarize-branch) (when (due? (cadr step)) (summarize-branch! agent run state)) #t]
      [(cut-vendor-data) (agent-save! agent session n (draft "vendor-data-cut" '())) #t]
      [(check start settle) (start-call! agent session state (cadr step) (car step)) #f]
      [(cancel)
       (start-call! agent session state (cadr step) 'settle)
       (cancel-call! agent session state (cadr step))
       #f]
      [(finish)
       (finish-call! agent session (cadr step)
         (make-outcome (string->symbol (caddr step)) (cadddr step)))
       #t]
      [(end-turn) (end-turn! agent session state (cadr step) (caddr step)) #t]))

  (define (end-turn! agent session state reason message)
    (when (agent-save! agent session (state-n state)
            (draft "turn-ended"
              (object (field "turn" (state-turn state)) (field "reason" reason)
                (optional "message" message) (field "waiting" (waiting-ids state)))))
      (for-each
        (lambda (hook)
          (let ([result (run-apart (hook-limit) (lambda () #f)
                          (lambda ()
                            ((cdr hook) (view-of agent session state) (string->symbol reason))))])
            (unless (eq? (car result) 'returned)
              (report session (hook-trouble (car hook) result)))))
        (registered-hooks (agent-registry agent) 'turn-ended))))

  (define (waiting-ids state) (list->vector (map pending-id (state-pending state))))

  ;; Waits until WHEN has come, or something else has. False when it has
  ;; come.
  (define (wait-until! agent session when)
    (define store (agent-store agent))
    (define left (if when (- when (milliseconds-now)) 0))
    (and (> left 0)
         (let ([version (version-of agent session)])
           (wait-store! store
             (lambda ()
               (or (not (eq? (agent-stage agent) 'running))
                   (not (= version (session-version store session)))))
             left)
           #t)))

  ;; ---------------------------------------------------------------- contexts

  ;; What the prompt sections say, and what was wrong with the others.
  (define (system-prompt agent session state)
    (let loop ([sections (prompt-sections (agent-registry agent))] [texts '()] [problems '()])
      (if (null? sections)
          (values (reverse texts) (reverse problems))
          (let* ([section (car sections)]
                 [result (run-apart (hook-limit) (lambda () #f)
                           (lambda () ((cdr section) (view-of agent session state))))]
                 [said (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(string? said) (loop (cdr sections) (cons said texts) problems)]
              [(and (not said) (eq? (car result) 'returned)) (loop (cdr sections) texts problems)]
              [else
               (loop (cdr sections) texts (cons (hook-trouble (car section) result) problems))])))))

  ;; SUMMARY is what a compaction adds to the record, or #f. False when
  ;; something came between.
  (define (open-context! agent session state why summary)
    (define old (state-context state))
    ;; A session gets the defaults of the day when it first asks a model.
    (define missing
      (if old
          '()
          (without-fields (default-settings (agent-registry agent))
            (map car (state-settings state)))))
    (let-values ([(system problems) (system-prompt agent session state)])
      (let ([settings (replace-fields missing (state-settings state))])
        (apply agent-save! agent session (state-n state)
          (append
            (if (null? missing) '() (list (draft "settings" missing)))
            (list
              (draft "context-opened"
                (object (field "why" why) (field "system" (list->vector system))
                  (field "tools" (list->vector (offered-tools agent state)))
                  (optional "effort" (json-ref settings "effort"))
                  (or summary (optional "summary" (and old (context-summary old))))
                  (if (null? problems) '() (field "problems" (list->vector problems)))))))))))

  (define (tool-difference agent state)
    (let* ([now (current-tools state)] [wanted (offered-tools agent state)]
           [added (remp (lambda (t) (equal? t (tool-named (json-ref t "name") now))) wanted)]
           [removed (remp (lambda (name) (tool-named name wanted))
                      (map (lambda (t) (json-ref t "name")) now))])
      (and (or (pair? added) (pair? removed))
           (object (field "added" (list->vector added)) (field "removed" (list->vector removed))))))

  ;; ---------------------------------------------------------------- asking the model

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
  (define (answer-from-model agent run state asked system tools effort messages)
    (define session (run-session run))
    (define name (setting state "provider"))
    (define provider (find-provider (agent-registry agent) name))
    (define model (setting state "model"))
    (define canceller (make-canceller))
    (define cancelled-at #f)
    (define (cancelled?) (state-cancelled? (state-of agent session)))
    (define (show! event kind name text)
      (live-append! (agent-live agent) session (format "~a.~a" asked (event-index event)) kind name
        asked text)
      (touch! (agent-store agent) session))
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
       (when (or (cancelled?) (eq? (agent-stage agent) 'stopped)) (cancel! canceller))
       (let ([result (run-apart #f given-up? ask)])
         (run-canceller-set! run #f)
         (case (car result)
           [(returned) (judged (cadr result) (+ 1 (state-tries state)))]
           [(raised) (failed-answer "provider" (condition-text (cadr result)))]
           [else (failed-answer "cancelled" "the user stopped the turn")]))]))

  (define (forget-live! agent session asked)
    (live-remove! (agent-live agent) session (lambda (p) (equal? (piece-asked p) asked)))
    (touch! (agent-store agent) session))

  (define (abandon! agent session asked answer)
    (define reply (answer-reply answer))
    (agent-save! agent session #f
      (draft "message-abandoned"
        (object (field "asked" asked)
          (optional "reply"
            (and reply (or (pair? (reply-parts reply)) (reply-usage reply)) (message->json reply)))
          (field "failure" (answer-failure answer))
          (optional "retry-at"
            (and (answer-retry-in answer) (+ (milliseconds-now) (answer-retry-in answer)))))))
    (forget-live! agent session asked))

  ;; Whether what the model said should be left for the next agent to ask for
  ;; again: this one ends, and cut it short.
  (define (cut-by-leaving? agent answer)
    (and (answer-failure answer) (eq? (agent-stage agent) 'stopped)))

  ;; What the hooks tell the model, or a string that says what was wrong.
  (define (told-by-hooks agent session state)
    (let loop ([hooks (registered-hooks (agent-registry agent) 'before-request)] [told '()])
      (if (null? hooks)
          (reverse told)
          (let* ([result (run-apart (hook-limit) (lambda () #f)
                           (lambda () ((cdar hooks) (view-of agent session state))))]
                 [said (and (eq? (car result) 'returned) (cadr result))])
            (cond
              [(string? said) (loop (cdr hooks) (cons said told))]
              [(and (not said) (eq? (car result) 'returned)) (loop (cdr hooks) told)]
              [else (hook-trouble (caar hooks) result)])))))

  (define (ask-model! agent run)
    (define session (run-session run))
    (define told (told-by-hooks agent session (state-of agent session)))
    (define trouble (and (string? told) told))
    ;; A hook may have saved something, and the user may have spoken, so what
    ;; to ask is worked out again.
    (let loop ()
      (let* ([s (state-of agent session)] [step (assq 'ask (next-step s))]
             [effort (setting s "effort")] [difference (tool-difference agent s)])
        (cond
          [(not step) (void)]
          ;; A model can be told of another effort, but not of none.
          [(and (state-effort s) (not effort))
           (open-context! agent session s "effort" #f)]
          [(apply agent-save! agent session (state-n s)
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
                (reply! agent run s (cdar (reverse saved)) trouble))]
          [else (loop)]))))

  ;; S is the state just before the request ASKED.
  (define (reply! agent run s asked trouble)
    (define session (run-session run))
    (define now (state-of agent session))
    (define context (state-context now))
    (define answer
      (if trouble
          (failed-answer "hook" trouble)
          (answer-from-model agent run s asked (items (context-system context))
            (map json->tool (context-tools context)) (context-effort context)
            (conversation (agent-folder agent) now #f #f))))
    (cond
      [(cut-by-leaving? agent answer) (void)]
      [(answer-failure answer) (abandon! agent session asked answer)]
      [else
       (agent-save! agent session #f
         (draft "message"
           (object (field "asked" asked) (field "reply" (message->json (answer-reply answer))))))
       (forget-live! agent session asked)]))

  ;; ---------------------------------------------------------------- summaries

  ;; Asks the model for a summary of TEXT. Calls USE! with the id of the
  ;; request and the reply, unless there is no summary, which is saved.
  (define (ask-for-summary! agent run state purpose text use!)
    (define session (run-session run))
    (define saved (agent-save! agent session (state-n state) (model-started state purpose '())))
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
                (answer-from-model agent run state asked (list summary-system) '()
                  (setting state "effort") (list (user-message text))))])
        (cond
          [(cut-by-leaving? agent answer) (void)]
          [(answer-failure answer) (abandon! agent session asked answer)]
          [else (use! asked (answer-reply answer)) (forget-live! agent session asked)]))))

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

  (define (summarize! agent run state)
    (define session (run-session run))
    (define point (compaction-point state))
    (ask-for-summary! agent run state "summary"
      (paragraphs summary-request
        (transcript (conversation (agent-folder agent) state #f (item-n point))))
      (lambda (asked reply)
        (define added (object (summary-fields asked reply) (field "kept" (item-id point))))
        (let loop ()
          (let ([s (state-of agent session)])
            (unless (open-context! agent session s "compaction" added) (loop)))))))

  ;; Ends the move that a summary-asked began.
  (define (summarize-branch! agent run state)
    (define session (run-session run))
    (define store (agent-store agent))
    (define to (json-ref (state-moving state) "to"))
    (define since (left-since store session (state-end state) to))
    (ask-for-summary! agent run state "branch-summary"
      (paragraphs branch-summary-request (json-ref (state-moving state) "instructions")
        (transcript (conversation (agent-folder agent) state since #f)))
      (lambda (asked reply)
        (define there (branch-at store session to))
        (define told (told-at store session there (reply-text reply)))
        (unless
          (save-when! store session #t
            (lambda (s)
              (and (state-moving s) (not (state-cancelled? s))
                   (list
                     (draft "moved"
                       (object (field "from" (state-end s)) (field "told" told)
                         (field "waiting" (waiting-ids s)) (summary-fields asked reply))))))
            there)
          (abandon! agent session asked
            (make-answer reply
              (object (field "kind" "cancelled") (field "message" "the user stopped the move"))
              #f)))))))
