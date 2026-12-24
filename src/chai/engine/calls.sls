(library (chai engine calls)
  (export start-call! left-call? cancel-call! finish-call! offered-tools begin-new-work! go-on-with-work! tell-work-to-end!)
  (import (chezscheme) (json) (ai) (chai engine json) (chai engine errors) (chai engine system)
    (chai engine apart) (chai engine live) (chai engine files) (chai engine storage)
    (chai engine state) (chai engine next-step) (chai engine store) (chai engine registry)
    (chai engine core) (chai engine patterns) (chai engine sessions) (chai engine client-tools))

  (define cancel-grace 5000)

  ;; Not an error of the tool's: nobody waits for the call any more.
  (define-condition-type &call-ended &error make-call-ended call-ended?)
  (define (over? c)
    (or (call-ended? c) (and (session-error? c) (eq? (session-error-kind c) 'closed))))
  (define (end-here)
    (raise (condition (make-call-ended) (make-message-condition "the call has ended"))))

  (define (tool->json tool)
    (object (field "name" (agent-tool-name tool)) (field "description" (agent-tool-description tool))
      (field "parameters" (agent-tool-parameters tool)) (agent-tool-traits tool)))

  ;; The engine's own, and those that clients have given this session, whatever
  ;; branch it is on. A plugin can have come to have a name since a client
  ;; offered it.
  (define (offered-tools engine session state)
    (define registry (registry-of engine state))
    (define wanted (state-setting state "tools"))
    (define unwanted (items (state-setting state "without-tools")))
    (define (named-by? patterns)
      (lambda (t) (exists (lambda (pattern) (matches? pattern (json-ref t "name"))) patterns)))
    (define all
      (append (map tool->json (registered-tools registry))
        (remp (lambda (t) (find-tool registry (json-ref t "name")))
          (apply append (map cdr (state-offered state))))))
    (define chosen (remp (named-by? unwanted) (if wanted (filter (named-by? (items wanted)) all) all)))
    (define (name-of t) (json-ref t "name"))
    ;; The names that the hooks leave. One that goes wrong is passed over: it
    ;; chooses what is offered, and not what may run.
    (define left
      (through-hooks engine registry 'tools (lambda () #f) (map name-of chosen)
        (lambda (names) (list (view-of engine session state) names))
        (lambda (said) (and (list? said) (for-all string? said)))
        (lambda (said hook names next) (next said))
        (lambda (trouble hook names next) (report session trouble) (next names))))
    (filter (lambda (t) (member (name-of t) left)) chosen))

  ;; The call as S has it while it has no result, or one that another call
  ;; makes and that has no record yet; #f once it has ended.
  (define (open-in s c)
    (define maker (and (call-state-by c) (find-call s (call-state-by c))))
    (cond
      [(find-call s (call-state-id c)) => (lambda (now) (and (not (call-state-done? now)) now))]
      [else (and maker (not (call-state-done? maker)) c)]))

  ;; (state . call), or #f once the call has its result.
  (define (current engine session c)
    (let* ([state (state-of engine session)] [now (open-in state c)]) (and now (cons state now))))

  (define (unfinished? engine session c)
    (guard (c [(session-error? c) #f]) (and (current engine session c) #t)))

  (define (as-it-was? engine session c)
    (let ([now (current engine session c)]) (and now (eq? (call-state-status (cdr now)) (call-state-status c)))))

  ;; What the first record of a call that another call made says of it.
  (define (introduction s c)
    (if (and (call-state-by c) (not (find-call s (call-state-id c))))
        (object (field "by" (call-state-by c)) (field "name" (call-state-name c))
          (field "arguments" (call-state-arguments c)))
        '()))

  ;; A call that a thread looks after.
  (define-record-type attempt (nongenerative) (sealed #t)
    (fields engine session
            call                  ; as it was when this began
            told                  ; its tool as the model was told of it, or #f
            tool
            (mutable locks)
            (mutable intent)      ; a list of what the tool gave intend!, or #f
            (mutable changed)     ; the arguments that hooks put in place of the model's, or #f
            (mutable rule)        ; the one that let it through, or #f
            (mutable child)       ; #f, or the session that tool named for its work, and
                                  ; what that had spent before
            (mutable stopped?)    ; whether its work was told to end
            (mutable nested)      ; how many calls it has made
            (mutable steps)       ; the names of the sessions that it has asked for
            (mutable heard)))     ; the turn that its child had come to when the tool ended,
                                  ; or #f while that was at work
  (define (attempt-id a) (call-state-id (attempt-call a)))
  (define (attempt-store a) (engine-store (attempt-engine a)))
  (define (attempt-state a) (state-of (attempt-engine a) (attempt-session a)))
  (define (attempt-tool-name a) (string->symbol (call-state-name (attempt-call a))))

  (define (new-attempt engine session state c told)
    (make-attempt engine session c told
      (cond
        [(not told) #f]
        [(json-ref told "client") (client-tool engine told)]
        [else (find-tool (registry-of engine state) (call-state-name c))])
      (call-state-locks c) (and (eq? (call-state-status c) 'started) (list (call-state-data c))) #f #f
      (and (call-state-child c) (cons (call-state-child c) (call-state-child-spent c))) #f 0 '() #f))
  (define (attempt-in engine session state c)
    (new-attempt engine session state c (tool-named (call-state-name c) (state-tools state))))

  ;; While a plugin has failed, a tool that is not there can be its, and then
  ;; only that tool could tell what became of what it began.
  (define (tool-can-return? a state)
    (and (not (attempt-tool a)) (some-failed? (registry-of (attempt-engine a) state))))

  (define (call-for a state services)
    (define c (attempt-call a))
    (define engine (attempt-engine a))
    (define told (attempt-told a))
    (define tool (attempt-tool a))
    (make-call (attempt-id a) (call-state-name c) (or (attempt-changed a) (call-state-arguments c) '())
      (view-of engine (attempt-session a) state) (command-environment engine state)
      (if (and tool (not (and told (json-ref told "client")))) (agent-tool-traits tool) (or told '())) services))

  ;; What the first record of a call says besides.
  (define (first-said a) (object (optional "arguments" (attempt-changed a)) (optional "rule" (attempt-rule a))))
  (define (said-first s a) (replace-fields (introduction s (attempt-call a)) (first-said a)))

  ;; The work that it goes on as, or #f.
  (define (work-of s a) (work-of-call s (attempt-id a)))

  (define (attempt-cancelled? a)
    ;; The next engine finds out what became of the call.
    (when (eq? (engine-stage (attempt-engine a)) 'stopped) (refuse 'closed "Chai is closed"))
    (let ([s (attempt-state a)])
      (if (work-of s a)
          (attempt-stopped? a)
          (or (not (open-in s (attempt-call a))) (state-cancelled? s)))))

  (define (wait-for-change a version)
    (define store (attempt-store a))
    (wait-store! store (lambda () (not (= version (session-version store (attempt-session a)))))))

  ;; The nth question of a call that is run again is the nth it asked.
  (define (asker a)
    (define engine (attempt-engine a))
    (define session (attempt-session a))
    (define id (attempt-id a))
    (define asked 0)
    (lambda (questions parent?)
      (define nth asked)
      (define parent-told? #f)
      (set! asked (+ asked 1))
      (when (and parent?
                 (let ([parent (state-parent (attempt-state a))])
                   (not (and parent (stored-session-exists? (storage (attempt-store a)) (car parent))))))
        (error 'ask-parent! "no other agent began this conversation"))
      (let loop ()
        (let* ([version (version-of engine session)] [s (attempt-state a)] [c (open-in s (attempt-call a))])
          (cond
            [(work-of s a) (error 'ask-user! "work in the background cannot ask")]
            [(or (not c) (state-cancelled? s)) (end-here)]
            [(> (length (call-state-answers c)) nth) (list-ref (call-state-answers c) nth)]
            [(and (not parent?) (state-setting s "unattended")) (error 'ask-user! "nobody is there to ask")]
            [(find (lambda (r) (equal? (asked-call r) id)) (state-requests s))
             => (lambda (request)
                  (when (and parent? (not parent-told?))
                    (tell-parent! a (state-parent s) (asked-id request) questions)
                    (set! parent-told? #t))
                  (wait-for-change a version)
                  (loop))]
            [else
             (engine-save! engine session (state-n s)
               (draft "request"
                 (object (field "call" id) (field "kind" "question") (field "questions" questions)
                   (if parent? (field "to" "parent") '()) (said-first s a))))
             (loop)])))))

  ;; PARENT is the session, with its call, that waits for this one.
  (define (tell-parent! a parent request questions)
    (define engine (attempt-engine a))
    (define child (attempt-session a))
    (define session (car parent))
    (define (work-name-of s)
      (find (lambda (w) (and (equal? (work-child w) child) (not (work-begun w)))) (state-works s)))
    (define (question-of name)
      (draft "work-asked"
        (object (field "work" name) (field "request" request) (field "questions" questions)) request))
    (define (waiting-call s)
      (find (lambda (c) (equal? (or (call-state-child c) (child-id session (call-state-id c))) child)) (open-calls s)))
    (let loop ()
      (when (attempt-cancelled? a) (end-here))
      (let* ([s (state-of engine session)] [call (waiting-call s)]
             [under-way (and call (find-under-way engine session (call-state-id call)))])
        (cond
          [(work-name-of s)
           => (lambda (w)
                (define here? (member (work-name w) (state-shown s)))
                (engine-save! engine session #f (question-of (work-name w)))
                (unless here?
                  (engine-save! engine session #f
                    (work-notice (work-name w) "info"
                      (format "~a, which was started on another branch, asks: ~a" (work-name w)
                        (json-ref (vector-ref questions 0) "text"))
                      (string-append "notice " request))))
                (wake-session! engine session))]
          ;; With the question, or the agent would be asked to go on before it
          ;; has that.
          [(and under-way
                ((under-way-to-background! under-way) "It has a question for you." (lambda (name) (list (question-of name)))))
           (loop)]
          ;; Its thread may not have come to it yet.
          [(and call (not under-way)) (pause! 20) (loop)]
          [else (error 'ask-parent! "the agent that began this conversation does not wait for it any more")]))))

  (define (work-notice work level text request)
    (draft "notice" (object (field "text" text) (field "level" level) (field "work" work)) request))

  (define (take-lock! a key)
    (unless
      (lock-for! (attempt-engine a) (attempt-session a) (attempt-id a) key
        (lambda () (attempt-cancelled? a)))
      (end-here))
    (unless (member key (attempt-locks a)) (attempt-locks-set! a (cons key (attempt-locks a)))))

  ;; CHILD is a session's id, or #f. What it has spent by now is not this
  ;; call's.
  (define (save-intent! a data child)
    (define c (attempt-call a))
    (define spent (if child (spent->json (state-of (attempt-engine a) child)) '#()))
    (define intent
      (object (field "data" data) (field "locks" (list->vector (attempt-locks a))) (optional "child" child)
        (if (equal? spent '#()) '() (field "child-spent" spent))))
    (unless
      (save-when-patiently! (attempt-store a) (attempt-session a)
        (lambda (s)
          (define work (and (begun-call? c) (work-of s a)))
          (cond
            [work (list (draft "work-started" (object (field "work" (work-name work)) intent)))]
            [(and (open-in s c) (not (state-cancelled? s)))
             (list (draft "tool-started" (object (field "call" (attempt-id a)) intent (said-first s a))))]
            [else #f])))
      (end-here))
    (when child (attempt-child-set! a (cons child spent)))
    (attempt-intent-set! a (list data)))

  ;; WHY is for the model, or #f when its own call asked for this. MORE gives
  ;; what else to save, for the name of the work.
  (define (to-background! a why more)
    (define name #f)
    (define c (attempt-call a))
    (define saved
      (save-when-patiently! (attempt-store a) (attempt-session a)
        (lambda (s)
          (define now (open-in s c))
          (define work (work-of s a))
          (cond
            [work (set! name (work-name work)) #f]
            [(and now (eq? (call-state-status now) 'started) (not (call-state-by c)) (not (state-cancelled? s))
                  (null? (nested-calls s (attempt-id a))))
             (set! name (new-work-name s (call-state-name c)))
             (cons
               (draft "tool-result"
                 (object (field "call" (attempt-id a)) (field "name" (call-state-name c)) (field "outcome" "running")
                   (field "parts"
                     (vector
                       (object (field "type" "text")
                         (field "text"
                           (format "~@[~a ~]It goes on in the background as ~a. You will be told when it ends." why name)))))
                   (field "work" name) (optional "child" (child-of a))))
               (more name))]
            [else (set! name #f) #f]))))
    (when saved (put-in-background! (attempt-engine a) (attempt-session a) (attempt-id a)))
    name)

  ;; The session that does all the work of the call, or #f.
  (define (child-of a)
    (or (and (attempt-child a) (car (attempt-child a)))
        (let ([child (child-id (attempt-session a) (attempt-id a))])
          (and (stored-session-exists? (storage (attempt-store a)) child) child))))

  (define (services-for a)
    (define engine (attempt-engine a))
    (define session (attempt-session a))
    (define id (attempt-id a))
    (make-services (lambda (data child) (save-intent! a data child)) (lambda (key) (take-lock! a key))
      (lambda (text)
        (live-append! (engine-live engine) session id 'output (call-state-name (attempt-call a)) #f text)
        (touch! (engine-store engine) session))
      (asker a) (lambda () (attempt-cancelled? a)) (lambda () (own-folder a))
      (lambda (call words)
        (in-environments (registry-of engine (attempt-state a)) call words))
      (lambda () (to-background! a #f (lambda (name) '()))) (lambda () (and (work-of (attempt-state a) a) #t))
      (lambda (name arguments) (run-nested! a name arguments)) (lambda (name) (begin-step! a name))))
  (define (begin-step! a name)
    (when (member name (attempt-steps a))
      (errorf (attempt-tool-name a) "there are two steps named ~s, and each must have a name of its own" name))
    (attempt-steps-set! a (cons name (attempt-steps a))))
  (define (own-folder a)
    (let ([path (work-folder (engine-folder (attempt-engine a)) (attempt-session a) (attempt-id a))])
      (ensure-folder! path)
      path))

  ;; What a tool registers while it runs goes where the tool itself is.
  (define (at-home tool thunk)
    (if (agent-tool-home tool) (call-as-plugin (agent-tool-home tool) thunk) (thunk)))

  (define (checked a result)
    (unless (or (outcome? result) (eq? result 'not-started))
      (errorf (attempt-tool-name a) "the tool gave ~s, which is not an outcome" result))
    result)

  (define (settle a call)
    (define tool (attempt-tool a))
    ;; It begins again from the top.
    (attempt-steps-set! a '())
    (if (and tool (agent-tool-settle tool))
        (guard (x [(over? x) (raise x)] [#t (unknown (condition-text x))])
          (checked a (at-home tool (lambda () ((agent-tool-settle tool) call (car (attempt-intent a)))))))
        (unknown "Chai stopped while this ran, and nothing can tell what became of it.")))

  (define (start a call)
    (guard (x [(over? x) (raise x)]
              [(attempt-intent a)
               (let ([outcome (settle a call)])
                 (if (eq? outcome 'not-started) (failed (condition-text x)) outcome))]
              [#t (failed (condition-text x))])
      (let ([outcome (checked a (at-home (attempt-tool a) (lambda () ((agent-tool-start (attempt-tool a)) call))))])
        (if (outcome? outcome)
            outcome
            (errorf (attempt-tool-name a) "the tool gave no outcome")))))

  (define (settle-or-start a call)
    (let ([outcome (settle a call)])
      (cond
        [(outcome? outcome) outcome]
        [(and (work-of (attempt-state a) a) (not (begun-call? (attempt-call a))))
         (unknown "Nothing is left of this work, and it is not known what became of it.")]
        [(attempt-cancelled? a) (failed "This did not run.")]
        [else (start a call)])))

  ;; What the hooks make of the arguments, or #f when they leave them, or a
  ;; verdict when one goes wrong.
  (define (changed-by-hooks engine registry call stop?)
    (through-hooks engine registry 'call-arguments stop? #f
      (lambda (changed) (list (if changed (call-with-arguments call changed) call)))
      arguments?
      (lambda (said hook changed next) (next said))
      (lambda (trouble hook changed next) (deny trouble))))
  (define (arguments? x)
    (and (list? x) (for-all (lambda (e) (and (pair? e) (string? (car e)))) x)
         (guard (c [(json-error? c) #f]) (json->string x) #t)))

  ;; #f when the user is asked first. What runs is what was judged, so the
  ;; arguments are changed before.
  (define (check-then-start a registry given unattended?)
    (let* ([engine (attempt-engine a)] [stop? (lambda () (attempt-cancelled? a))]
           [by-hooks (changed-by-hooks engine registry given stop?)] [changed (and (not (verdict? by-hooks)) by-hooks)]
           [call (if changed (call-with-arguments given changed) given)]
           [verdict (if (verdict? by-hooks) by-hooks (verdict-of engine registry call stop?))])
      (when changed (attempt-changed-set! a changed))
      (case (verdict-kind verdict)
        [(allow)
         (attempt-rule-set! a (json-ref (verdict-details verdict) "rule"))
         (start a call)]
        [(deny) (make-outcome 'denied (verdict-text verdict))]
        [else
         (cond
           [unattended?
            (make-outcome 'denied "This needs the user's approval, and nobody is there to ask.")]
           [else
            (ask-approval! a verdict)
            #f])])))

  ;; HOW: check, start or settle. #f when there is none yet, or nobody waits
  ;; for it any more.
  (define (outcome-of a how)
    (define engine (attempt-engine a))
    (define session (attempt-session a))
    (define state (attempt-state a))
    (define registry (registry-of engine state))
    (define c (attempt-call a))
    (define name (call-state-name c))
    (define told (attempt-told a))
    (define call (call-for a state (services-for a)))
    (define (offered) (offered-tools engine session state))
    (guard (x [(call-ended? x)
               (and (work-of (attempt-state a) a) (make-outcome 'cancelled "This was stopped."))])
      (let ([outcome
             (cond
               [(eq? how 'settle) (settle-or-start a call)]
               [(begun-call? c)
                (cond
                  [(not (attempt-tool a)) (not-run (format "There is no tool named ~s." name))]
                  [(not (file-directory? (state-folder state))) (not-run (missing-folder state))]
                  [else (start a call)])]
               [(and told (json-ref told "client") (not (member told (offered))))
                (not-run "This tool changed after you were last told about it. Read its new description first.")]
               [(not (attempt-tool a)) (not-run (format "There is no tool named ~s." name))]
               [(not (call-state-arguments c))
                (not-run "The arguments are not a JSON object.")]
               [(and (state-borrowed? state) (not (tool-named name (offered))))
                (make-outcome 'denied
                  (format "You may not use ~a here. You may use: ~{~a~^, ~}." name
                    (map (lambda (t) (json-ref t "name")) (offered))))]
               [(not (file-directory? (state-folder state)))
                (not-run (missing-folder state))]
               [(eq? how 'start) (start a call)]
               [else (check-then-start a registry call (state-setting state "unattended"))])])
        (note-heard! a)
        (and outcome (after-hooks engine registry call outcome)))))

  (define (missing-folder state) (format "The session's folder ~a is not there." (state-folder state)))

  (define (note-heard! a)
    (define child (child-of a))
    (define s (and child (guard (c [(session-error? c) #f]) (state-of (attempt-engine a) child))))
    (attempt-heard-set! a (and s (finished? s) (state-turn s))))

  ;; Until the child of A is at rest again.
  (define (wait-for-child a)
    (define engine (attempt-engine a))
    (define store (attempt-store a))
    (define child (child-of a))
    (let loop ()
      (let ([version (version-of engine child)])
        (unless (or (attempt-cancelled? a) (finished? (state-of engine child)))
          (wait-store! store (lambda () (not (= version (session-version store child)))) 1000)
          (loop)))))

  ;; A cancel can come before its tool has said what to end. Of work that no
  ;; call began the state knows it first.
  (define (tell-tool-to-end a)
    (define state (attempt-state a))
    (define begun (let ([w (work-of state a)]) (and w (work-begun w))))
    (define intent
      (or (attempt-intent a)
          (and begun (eq? (call-state-status (begun-call begun)) 'started) (list (call-state-data (begun-call begun))))))
    (when (and (attempt-tool a) (agent-tool-cancel (attempt-tool a)) intent)
      (at-home (attempt-tool a)
        (lambda ()
          ((agent-tool-cancel (attempt-tool a)) (call-for a state (services-to-end (lambda () (own-folder a))))
           (car intent))))))

  (define (trouble? c) (and c (not (session-gone? c))))

  ;; What others can have the thread of A do.
  (define (handle a)
    (make-under-way
      (lambda ()
        (attempt-stopped?-set! a #t)
        ;; Of what has not begun there is no tool to tell, and a stop must hold
        ;; though Chai dies now.
        (unless (and (begun-call? (attempt-call a)) (end-work! a (make-outcome 'cancelled "This was stopped before it began.") not-started?))
          (tell-tool-to-end a)
          (when (work-of (attempt-state a) a) (start-thread (lambda () (give-up-work! a)) (lambda (c) (tell-trouble a c))))))
      (lambda (why more) (to-background! a why more))
      (lambda () (attempt-stopped? a))))
  (define (not-started? w) (eq? (call-state-status (begun-call (work-begun w))) 'allowed))
  (define (tell-trouble a c) (when (trouble? c) (report (attempt-id a) c)))

  (define not-ended "This was stopped. It did not end when it was told to, and may still be running.")

  (define (give-up-work! a)
    (unless (wait-for-end (attempt-engine a) (attempt-session a) (lambda (s) (work-of s a)))
      (finish-work! a (make-outcome 'cancelled not-ended))))

  ;; It can have gone to the background just before. False as finish-work!
  ;; says.
  (define (finish! a outcome)
    (or (and (not (begun-call? (attempt-call a)))
             (finish-call! (attempt-engine a) (attempt-session a) (attempt-call a) outcome (first-said a)))
        (finish-work! a outcome)))

  ;; All of it is on a thread of its own.
  (define (run-attempt! a how)
    (define engine (attempt-engine a))
    (define session (attempt-session a))
    (define id (attempt-id a))
    (start-thread
      (lambda ()
        (let loop ([how how])
          (let ([outcome (outcome-of a how)])
            (when (and outcome (not (finish! a outcome)))
              (wait-for-child a)
              (loop 'settle)))))
      (lambda (x)
        (when (trouble? x)
          (cond
            [(guard (y [#t #f]) (work-of (attempt-state a) a))
             (report id x)
             (guard (y [#t (report id y)]) (finish-work! a (unknown (condition-text x))))]
            ;; The loop would find the call without a result, and start it again.
            [(and (unfinished? engine session (attempt-call a)) (fail-run! engine session x)) (void)]
            [else (report id x)]))
        (end-call! engine session id))))

  ;; Whether nothing is done about the call for now, as its tool can return.
  (define (left-call? engine session state c)
    (and (eq? (call-state-status c) 'started) (not (state-cancelled? state))
         (tool-can-return? (attempt-in engine session state c) state)))

  ;; Unless a thread is at it already. That one may have ended since STATE was
  ;; read, and the call's locks be another's by now.
  (define (start-call! engine session state c how)
    (define a (attempt-in engine session state c))
    (when (and (not (left-call? engine session state c)) (begin-call! engine session (call-state-id c) (handle a)))
      (if (as-it-was? engine session c)
          (run-attempt! a how)
          (end-call! engine session (call-state-id c)))))

  ;; Of work that goes on and that no thread looks after yet. False when it is
  ;; left as it is, since its tool can return.
  (define (go-on-with-work! engine session w)
    (define state (state-of engine session))
    (define a (attempt-at-work engine session state w))
    (define (hold-locks!)
      (for-each (lambda (key) (hold-lock! engine session (work-call w) key)) (attempt-locks a)))
    (cond
      [(tool-can-return? a state) (hold-locks!) #f]
      [else
       (when (begin-work! engine session (work-call w) (handle a))
         (cond
           [(work-of (attempt-state a) a)
            (hold-locks!)
            (run-attempt! a (if (and (work-begun w) (not-started? w)) 'start 'settle))]
           ;; It came to its end since W was read.
           [else (end-call! engine session (work-call w))]))
       #t]))
  (define (attempt-at-work engine session state w)
    (define store (engine-store engine))
    (define (of-a-call)
      (let* ([there (branch-at store session (stored-parent (result-of-call (storage store) session (work-call w) 0)))]
             [c (find-call there (work-call w))])
        ;; What a branch says is not all of a session's state.
        (new-attempt engine session state c (tool-named (call-state-name c) (state-tools there)))))
    (define (of-none begun)
      (let ([tool (find-tool (registry-of engine state) (work-tool w))])
        (new-attempt engine session state (begun-call begun) (and tool (tool->json tool)))))
    (cond [(work-begun w) => of-none] [else (of-a-call)]))

  ;; Work that no call began: the TOOL is run with ARGUMENTS, and nobody waits
  ;; for it. ORIGIN is as a record says it, and END is what the end does. What
  ;; the user begins is his own doing; what a plugin begins is judged as a call
  ;; would be. Gives its name; with the REQUEST of an earlier one, the name of
  ;; that.
  (define (begin-new-work! engine session tool arguments origin end request)
    (define store (engine-store engine))
    (define state (state-of engine session))
    (define registry (registry-of engine state))
    (define id (string-append "w" (random-id)))
    (define found (find-tool registry tool))
    (define (judged)
      (define a (new-attempt engine session state (new-begun-call id tool arguments) (tool->json found)))
      (define given (call-for a state (services-for a)))
      (define (stopped?) #f)
      (define changed (changed-by-hooks engine registry given stopped?))
      (define verdict
        (if (verdict? changed)
            changed
            (verdict-of engine registry (if changed (call-with-arguments given changed) given) stopped?)))
      (case (verdict-kind verdict)
        [(allow) (or changed arguments)]
        [(deny) (refuse 'refused (verdict-text verdict))]
        [else
         (let ([why
                (string-append (verdict-text verdict)
                  (if (json-ref (verdict-details verdict) "rule") "" (format "\nThe session's mode is ~a." (state-setting (configured-state engine state) "mode"))))])
           (engine-save! engine session #f
             (draft "notice"
               (object (field "level" "warning") (optional "from" (plugin-name-here))
                 (field "text" (string-append "This was not begun, as it needs your approval and is no call that could wait for it: " why)))))
           (refuse 'refused (string-append "this needs the user's approval: " why)))]))
    (when (engine-problem engine) (refuse 'refused (engine-problem engine)))
    (let* ([earlier (and request (stored-request (storage store) session request))]
           [saved
            (or earlier
                (let ([arguments
                       (cond
                         [(not found) (refuse 'refused (format "there is no tool named ~s" tool))]
                         [(equal? (json-ref origin "kind") "user") arguments]
                         [else (judged)])])
                  (stored-record (storage store) session
                    (cdar
                      (save-when-patiently! store session
                        (lambda (s)
                          (list
                            (draft "work-begun"
                              (object (field "work" (new-work-name s tool)) (field "call" id) (field "tool" tool) (field "arguments" arguments)
                                (field "origin" origin) (field "end" end))
                              request))))))))]
           [name
            (if (string=? (stored-type saved) "work-begun")
                (json-ref (string->json (stored-body saved)) "work")
                (refuse 'refused "this request was made for something else, and not for work" request))]
           [w (find-work (state-of engine session) name)])
      ;; The next engine goes on with it when this one is about to end.
      (when (and w (eq? (engine-stage engine) 'running) (not (find-under-way engine session (work-call w))))
        (go-on-with-work! engine session w))
      name))

  ;; Has the work W end. Its tool is told before this returns, as a stop that
  ;; was promised must outlive the engine. False when it is left as it is, as
  ;; nothing could tell its tool.
  (define (tell-work-to-end! engine session w)
    (cond
      [(or (find-under-way engine session (work-call w)) (go-on-with-work! engine session w))
       (let ([entry (find-under-way engine session (work-call w))])
         (when entry ((under-way-stop! entry)))
         (touch! (engine-store engine) session)
         #t)]
      [(and (work-begun w) (not-started? w))
       ((under-way-stop! (handle (attempt-at-work engine session (state-of engine session) w))))
       #t]
      [else #f]))

  (define (saved-outcome engine session id)
    (let ([body (string->json (stored-body (result-of-call (storage (engine-store engine)) session id 0)))])
      (make-outcome (string->symbol (json-ref body "outcome")) (parts->content (engine-folder engine) (json-ref body "parts"))
        (json-ref body "details"))))

  ;; The nth call that a call makes when it is run again is the nth it made.
  (define (run-nested! a name arguments)
    (define engine (attempt-engine a))
    (define session (attempt-session a))
    (define nth (+ (attempt-nested a) 1))
    (define id (format "~a.~a" (attempt-id a) nth))
    (define (status->how status)
      (case status [(new) 'check] [(allowed) 'start] [else 'settle]))
    (attempt-nested-set! a nth)
    (let loop ()
      (define version (version-of engine session))
      (define s (attempt-state a))
      (define c (or (find-call s id) (new-nested-call id (attempt-id a) name arguments)))
      (when (work-of s a) (error 'call-tool! "work in the background cannot call other tools"))
      (cond
        [(call-state-done? c) (saved-outcome engine session id)]
        [(attempt-cancelled? a) (end-here)]
        [(eq? (call-state-status c) 'denied)
         (finish-call! engine session c (make-outcome 'denied (refusal-text c)) '())
         (loop)]
        [(eq? (call-state-status c) 'asked) (wait-for-change a version) (loop)]
        [else
         (let ([b
                (new-attempt engine session s c
                  (or (tool-named name (state-tools s)) (tool-named name (offered-tools engine session s))))])
           (if (and (not (left-call? engine session s c)) (begin-call! engine session id (handle b)))
               (dynamic-wind
                 void
                 (lambda ()
                   (let ([outcome (outcome-of b (status->how (call-state-status c)))])
                     (when outcome (finish! b outcome))))
                 (lambda () (end-call! engine session id)))
               (wait-for-change a version))
           (loop))])))

  ;; Each hook is told what those before it came to, or #f. No later one can
  ;; lift a refusal, but it can answer a question.
  (define (verdict-of engine registry call cancelled?)
    (define (allows? verdict) (and verdict (eq? (verdict-kind verdict) 'allow)))
    (or
      (through-hooks engine registry 'call cancelled? #f (lambda (judged) (list call judged)) verdict?
        (lambda (said hook judged next)
          (cond
            [(eq? (verdict-kind said) 'deny) said]
            [(and (allows? said) (allows? judged)) (next judged)]
            [else (next said)]))
        (lambda (trouble hook judged next) (deny trouble)))
      allow))

  (define (ask-approval! a verdict)
    (define c (attempt-call a))
    (save-when-patiently! (attempt-store a) (attempt-session a)
      (lambda (s)
        (let ([now (open-in s c)])
          (and now (eq? (call-state-status now) 'new) (not (state-cancelled? s))
               (list (draft "request"
                       (object (field "call" (attempt-id a)) (field "kind" "approval")
                         (field "text" (verdict-text verdict)) (verdict-details verdict)
                         (replace-fields (introduction s c) (optional "arguments" (attempt-changed a)))))))))))

  (define (after-hooks engine registry call outcome)
    (define (changed content details ends-turn?)
      (let ([new (make-outcome (outcome-kind outcome) content details)]) (if ends-turn? (ending-turn new) new)))
    (if (memq (outcome-kind outcome) '(done failed))
        (through-hooks engine registry 'result (lambda () #f) outcome (lambda (outcome) (list call outcome)) outcome?
          (lambda (said hook outcome next)
            (next (changed (outcome-content said) (outcome-details said) (outcome-ends-turn? said))))
          (lambda (trouble hook outcome next)
            (next (changed (format "[The output is withheld: ~a]" trouble) #f (outcome-ends-turn? outcome)))))
        outcome))

  ;; What the CHILD has spent beyond what it had BEFORE.
  (define (spent-since engine child before)
    (define (less e)
      (define old
        (find (lambda (b) (and (equal? (json-ref b "provider") (json-ref e "provider")) (equal? (json-ref b "model") (json-ref e "model"))))
          (items before)))
      (map (lambda (f)
             (let ([earlier (and old (number? (cdr f)) (json-ref old (car f)))])
               (if earlier (cons (car f) (max 0 (- (cdr f) earlier))) f)))
           e))
    (guard (c [(and (session-error? c) (memq (session-error-kind c) '(unreadable no-session))) #f])
      (list->vector (map less (items (spent->json (state-of engine child)))))))

  ;; What the sessions that worked for the call ID have spent, CHILD beyond what
  ;; it had BEFORE; or #f.
  (define (spent-for-call engine session id child before)
    (let ([all
           (filter values
             (map (lambda (c) (spent-since engine c (and (equal? c child) before))) (children-of-call engine session id child)))])
      (and (pair? all) (list->vector (apply append (map vector->list all))))))

  ;; Three values: the parts, the files that they name, and what was spent.
  (define (to-save engine session id outcome child before)
    (let*-values ([(whole media-files) (content->parts (outcome-content outcome))]
                  [(parts text-files) (bounded-parts (engine-folder engine) whole)])
      (values parts (append media-files text-files) (spent-for-call engine session id child before))))

  ;; What a call held while it was at work, which nobody needs any more.
  (define (let-go! engine session id)
    (unlock-for! engine session id)
    (live-remove! (engine-live engine) session (lambda (p) (string=? (piece-key p) id)))
    (remove-work-folder! (engine-folder engine) session id)
    (tell-result-saved! engine session id)
    ;; A tool that does not end when it is told to must not keep its session
    ;; at work.
    (end-call! engine session id))

  ;; What a call made cannot go on without it.
  (define (finish-nested! engine session id)
    (define s (state-of engine session))
    (for-each
      (lambda (c)
        (define started? (eq? (call-state-status c) 'started))
        (when started? (tell-tool-to-end (attempt-in engine session s c)))
        (finish-call! engine session c
          (if started?
              (unknown "The call that made this one ended first.")
              (not-run "The call that made this one ended first."))
          '()))
      (nested-calls s id)))

  ;; The first result that a call gets is the one it has. FIRST is what
  ;; first-said gives. False when it has one already.
  (define (finish-call! engine session c outcome first)
    (define id (call-state-id c))
    (define (kind s)
      (if (and (state-cancelled? s) (not (eq? (outcome-kind outcome) 'done)))
          "cancelled"
          (symbol->string (outcome-kind outcome))))
    (finish-nested! engine session id)
    (let*-values ([(now) (or (find-call (state-of engine session) id) c)]
                  [(parts files spent)
                   (to-save engine session id outcome (call-state-child now) (call-state-child-spent now))])
      (and
        (save-when-patiently! (engine-store engine) session
          (lambda (s)
            (and (open-in s c)
                 (list
                   (draft "tool-result"
                     (object (field "call" id) (field "name" (call-state-name c)) (field "outcome" (kind s))
                       (field "parts" parts) (optional "details" (outcome-details outcome))
                       (replace-fields (without-fields (introduction s c) '("name")) first)
                       (if (outcome-ends-turn? outcome) (field "ends-turn" #t) '())
                       (optional "spent" spent))
                     #f files)))))
        (begin (let-go! engine session id) #t))))

  ;; The user is told what the model may not be told where it is now, and what
  ;; only he can look into. False when the session that did the work has gone on
  ;; since its tool ended: a message had come that is to be answered too.
  (define (finish-work! a outcome) (end-work! a outcome (lambda (w) #t)))
  ;; #f also when it is not work that is TO-END? any more.
  (define (end-work! a outcome to-end?)
    (define engine (attempt-engine a))
    (define session (attempt-session a))
    (define id (attempt-id a))
    (define tool (attempt-tool a))
    (define child
      (and (memq (outcome-kind outcome) '(done failed)) (not (attempt-stopped? a)) tool (agent-tool-settle tool) (child-of a)))
    (define kind
      (if (and (attempt-stopped? a) (not (eq? (outcome-kind outcome) 'done))) 'cancelled (outcome-kind outcome)))
    (define (heard-all? state-of)
      (or (not child)
          (let ([s (state-of child)]) (and (finished? s) (eqv? (state-turn s) (attempt-heard a))))))
    (let-values ([(parts files spent)
                  (to-save engine session id outcome (and (attempt-child a) (car (attempt-child a)))
                    (and (attempt-child a) (cdr (attempt-child a))))])
      (define (drafts s w)
        (define name (work-name w))
        (cons
          (draft "work-ended"
            (object (field "work" name) (field "outcome" (symbol->string kind)) (field "parts" parts)
              (optional "details" (outcome-details outcome)) (optional "spent" spent))
            #f files)
          (cond
            [(eq? kind 'unknown)
             (list (work-notice name "warning" (format "It is not known what became of ~a." name) #f))]
            [(and (not (work-begun w)) (not (member name (state-shown s))))
             (list (work-notice name "info"
                     (format "~a, which was started on another branch, has ended: ~a." name kind) #f))]
            [else '()])))
      (let loop ()
        (let* ([s (state-of engine session)] [w (work-of-call s id)])
          (cond
            [(not w) #t]
            [(not (to-end? w)) #f]
            [(save-while-patiently! (engine-store engine) session (state-n s) (drafts s w) heard-all?)
             (let-go! engine session id)
             (wake-session! engine session)
             #t]
            [(heard-all? (lambda (session) (state-of engine session))) (loop)]
            [else #f])))))

  ;; Whether what GOING? tells of the state ends in time.
  (define (wait-for-end engine session going?)
    (define store (engine-store engine))
    (define end (+ (monotonic-milliseconds) cancel-grace))
    (let loop ()
      (let ([version (version-of engine session)] [left (- end (monotonic-milliseconds))])
        (cond
          [(not (going? (state-of engine session))) #t]
          [(<= left 0) #f]
          [else
           (wait-store! store (lambda () (not (= version (session-version store session)))) left)
           (loop)]))))

  (define (cancel-call! engine session c)
    (define id (call-state-id c))
    (define begun? #f)
    (when (begin-cancel! engine session id)
      (start-thread
        (lambda ()
          (set! begun? #t)
          (when (as-it-was? engine session c)
            (tell-tool-to-end (attempt-in engine session (state-of engine session) c))))
        (lambda (x)
          (cond
            [begun?
             (when (trouble? x) (report id x))
             (guard (x [(session-gone? x) (void)])
               (unless (wait-for-end engine session (lambda (s) (open-in s c)))
                 (finish-call! engine session c
                   (make-outcome 'cancelled not-ended)
                   '())))]
            [else
             (forget-cancel! engine session id)
             (fail-run! engine session x)]))))))
