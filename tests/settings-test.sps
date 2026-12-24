;;; Settings by layer, agents, what one message has for itself, the queue, and
;;; when room is made.
(import (chezscheme) (test) (support) (scripted) (json) (ai) (chai engine) (chai plugin)
  (only (ai format) request-messages request-system request-tools request-cache)
  (only (chai engine system) path-join)
  (chai engine settings) (chai engine models) (only (chai engine core) engine-registry) (only (chai engine registry) call-with-registry)
  (only (chai engine errors) condition-text))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script engine session) lines (add ...) body ...)
     (let ([script (make-script lines)])
       (call-with-test-engine (scripted-plugins script add ...)
         (lambda (engine session) body ...)))]))

(define (now engine s name) (get (session-state engine s) "settings" name))
(define (last-asked engine s) (last-body engine s "model-started"))
(define (last-request script) (car (script-requests script)))
(define (agent name . fields) (lambda () (register-agent! name fields)))
(define echo (tool "echo" (lambda (call) (done "x"))))

(test "what was chosen since the agent was comes before the agent's, and that before the rest"
  (with-script (script engine s) '()
    ((agent "a" '(model . "of-a") '(steps . 7)) (agent "b" '(description . "none of its own")))
    (check-equal? "m1" (now engine s "model"))
    (change-settings! engine s '((model . "mine") (effort . high)))
    (change-settings! engine s '((agent . "a")))
    (check-equal? '("of-a" 7 "high") (map (lambda (n) (now engine s n)) '("model" "steps" "effort")))
    (say engine s "x")
    (check-equal? "of-a" (get (last-asked engine s) "model"))
    (check-equal? "a" (get (session-state engine s) "agent"))
    (change-settings! engine s '((model . "other")))
    (check-equal? "other" (now engine s "model"))
    ;; Taken away, the agent's counts again.
    (change-settings! engine s '((model . #f)))
    (check-equal? "of-a" (now engine s "model"))
    (change-settings! engine s '((agent . "b")))
    (check-equal? "m1" (now engine s "model"))
    (change-settings! engine s '((agent . "a") (model . "both")))
    (check-equal? "both" (now engine s "model"))
    (change-settings! engine s '((agent . #f)))
    (check-equal? '(#f #f) (list (get (session-state engine s) "agent") (now engine s "steps")))))

(test "of an agent's models the first of the session's provider is taken, else the first there is"
  (with-script (script engine s) '()
    ((lambda () (register-provider! "second" (script-provider (make-script '()))))
     (agent "a" '(model "none/x" "second/y" "scripted/z")) (agent "b" '(model "none/x" "second/y")) (agent "c" '(model "none/x")))
    (say engine s "x")
    (for-each
      (lambda (name provider model)
        (change-settings! engine s (list (cons 'agent name)))
        (check-equal? (list provider model) (list (now engine s "provider") (now engine s "model"))))
      '("a" "b" "c") '("scripted" "second" "scripted") '("z" "y" "m1"))))

(test "an agent that has gone is still the session's, and a wrong one is refused"
  (let ([folder (new-folder)] [script (make-script '())])
    (call-with-engine folder (scripted-plugins script (agent "a" '(text . "Be brief.")))
      (lambda (engine) (create-session! engine folder '((agent . "a")) "s")))
    (call-with-engine folder (scripted-plugins script)
      (lambda (engine)
        (say engine "s" "x")
        (check-equal? '("Be brief.") (request-system (last-request script)))
        (check-raises assertion-violation? (change-settings! engine "s" '((agent . "a"))))
        (check-raises assertion-violation? (change-settings! engine "s" '((agent . ((name . "x") (nonsense . 1))))))))
    (check-raises assertion-violation?
      (call-with-engine folder (scripted-plugins script (agent "a" '(prompt . "sometimes"))) void))
    (remove-folder folder)))

;; Of a setting that each layer has, the last one's counts, and the one below
;; once that is taken away.
(test "init.ss, a project, the agent, what is chosen by hand and a message come one after the other"
  (with-script (script engine s) '()
    ((lambda ()
       (set-default-settings! '((effort . low) (max-output . 1)))
       (register-source! "project"
         (lambda (folder) (list (registrations "project" folder (lambda () (set-default-settings! '((effort . medium)))))))))
     (agent "a" '(effort . high)))
    (define (asked-with) (get (last-asked engine s) "effort"))
    (define (ask! . settings) (send! engine s "x" 'follow-up #f settings) (wait engine s) (asked-with))
    (check-equal? "medium" (ask!))
    (check-equal? 1 (now engine s "max-output"))
    (change-settings! engine s '((agent . "a")))
    (check-equal? "high" (ask!))
    (change-settings! engine s '((effort . xhigh)))
    (check-equal? "xhigh" (ask!))
    (check-equal? "max" (ask! '(effort . max)))
    (check-equal? "xhigh" (ask!))
    (change-settings! engine s '((effort . #f)))
    (check-equal? "high" (ask!))
    (change-settings! engine s '((agent . #f)))
    (check-equal? "medium" (ask!))))

(test "a session that had no model yet takes the one that the configuration has now"
  (let ([folder (new-folder)] [script (make-script '())])
    (define (provider) (register-provider! "scripted" (script-provider script)))
    (call-with-engine folder (lambda () (provider) (set-default-settings! '((steps . 9))))
      (lambda (engine)
        (create-session! engine folder '() "s")
        (say engine "s" "x")
        (check-equal? "no provider is set" (get (last-body engine "s" "turn-ended") "message"))))
    (call-with-engine folder (scripted-plugins script)
      (lambda (engine)
        (continue! engine "s")
        (wait engine "s")
        (check-equal? "ok x" (last-reply engine "s"))
        (check-equal? 9 (now engine "s" "steps"))))
    (remove-folder folder)))

(define (told script) (filter (lambda (m) (and (pair? m) (eq? (car m) 'told))) (shown (last-request script))))

(test "what differs in another agent's prompt and tools is told after the conversation, on each branch"
  (with-script (script engine s) '()
    ((lambda () (register-prompt-section! "identity" (lambda (session) "You are."))) echo
     (agent "chai" '(text . "Do it.")) (agent "plan" '(text . "Only plan.") '(tools)))
    (change-settings! engine s '((agent . "chai")))
    (say engine s "one" "two")
    (check-equal? '("You are." "Do it.") (request-system (last-request script)))
    (change-settings! engine s '((agent . "plan")))
    (say engine s "three" "four")
    (check-equal? 1 (length (told script)))
    (check (contains? (cadar (told script)) "Only plan."))
    (check (member '(tools () ("echo")) (shown (last-request script))))
    ;; Where the branch knows the agent before, the one of today is told.
    (move! engine s (said-id engine s "two"))
    (say engine s "again")
    (check (contains? (cadr (car (reverse (told script)))) "Only plan."))
    (change-settings! engine s '((agent . "chai")))
    (say engine s "back")
    (check (contains? (cadr (car (reverse (told script)))) "Do it."))
    (check-equal? 1 (count-of "context-opened" engine s))
    (check-equal? '("You are." "Do it.") (request-system (last-request script)))))

(test "an agent whose text stands in place of the prompt has a context of its own"
  (with-script (script engine s) '()
    ((lambda ()
       (register-prompt-section! "identity"
         (lambda (session) (and (not (equal? (json-ref (session-agent session) "prompt") "replace")) "You are."))))
     (agent "mail" '(text . "Mail only.") '(prompt . "replace")))
    (say engine s "one")
    (change-settings! engine s '((agent . "mail")))
    (say engine s "two")
    (check-equal? '("Mail only.") (request-system (last-request script)))
    (check-equal? "agent" (get (last-body engine s "context-opened") "why"))
    (change-settings! engine s '((agent . #f) (prompt . "And more.")))
    (say engine s "three")
    (check-equal? '("You are." "And more.") (request-system (last-request script)))
    (check-equal? "one" (car (shown (last-request script))))))

(define (send-with engine s text settings)
  (send! engine s text 'follow-up #f settings))

(test "a message's settings hold for the turn that it begins, also when that is gone on with"
  (with-script (script engine s) '(("go" ((call "echo")) ((tries (fail quota "no" #f)) "end"))
                                   ("own" ((call "echo")) ((tries ((fail quota "no" #f)) "end")))) (echo)
    (send-with engine s "own" '((model . "own") (steps . 9)))
    (wait engine s)
    (check-equal? "failed" (get (last-body engine s "turn-ended") "reason"))
    (continue! engine s)
    (wait engine s)
    (check-equal? '("own" "own" "own") (map (lambda (b) (get b "model")) (bodies engine s "model-started")))
    (say engine s "next")
    (check-equal? "m1" (get (last-asked engine s) "model"))
    (check-raises assertion-violation? (send-with engine s "x" '((folder . "/"))))
    (check-raises assertion-violation? (send! engine s "x" 'steer #f '((model . "m"))))))

(define (takes engine s) (map (lambda (b) (vector-length (get b "takes"))) (bodies engine s "model-started")))

(test "the queue goes one by one or together, and follow-ups with other settings go apart"
  (for-each
    (lambda (settings expected)
      (let ([engine-box (box #f)])
        (define (fill call)
          (let ([engine (unbox engine-box)])
            (for-each (lambda (t) (send! engine "s" t 'steer)) '("s1" "s2"))
            (for-each (lambda (t) (send! engine "s" t)) '("f1" "f2"))
            (send-with engine "s" "f3" '((model . "own")))
            (send! engine "s" "f4"))
          (done "x"))
        (with-script (script engine s) '(("go" ((call "fill")) "end")) ((tool "fill" fill))
          (set-box! engine-box engine)
          (change-settings! engine s settings)
          (say engine s "go")
          (check-equal? expected (takes engine s)))))
    '(() ((follow-ups . all)) ((steering . one-at-a-time)))
    '((1 2 1 1 1 1) (1 2 2 1 1) (1 1 1 1 1 1 1))))

(test "a session has the tools that its patterns name"
  (with-script (script engine s) '() (echo (tool "edit" done) (tool "editor_read" done) (tool "editor_write" done))
    (define (names) (map tool-name (request-tools (last-request script))))
    (change-settings! engine s '((tools "editor_*" "echo") (without-tools "*_write")))
    (say engine s "a")
    (check-equal? '("echo" "editor_read") (names))
    (change-settings! engine s '((tools . ()) (without-tools . #f)))
    (say engine s "b")
    (check (member '(tools () ("echo" "editor_read")) (shown (last-request script))))))

(test "the folder, the cache and a branch's summary are as the session has them set"
  (with-script (script engine s) '(("go" ((call "where")) "end")) ((tool "where" (lambda (call) (done (call-folder call)))))
    (change-settings! engine s '((folder . "/usr") (cache . long) (branch-summary . on) (compaction-instructions . "In rhyme.")))
    (say engine s "go" "two")
    (check-equal? '(("where" "done" "/usr")) (results engine s))
    (check-equal? 'long (request-cache (last-request script)))
    (let-values ([(moved messages) (move! engine s (said-id engine s "two"))]) (check-equal? 'after-summary moved))
    (wait engine s)
    (say engine s "three")
    (compact! engine s)
    (wait engine s)
    (check (exists (lambda (r) (let ([m (car (shown r))]) (and (string? m) (contains? m "In rhyme.")))) (script-requests script)))
    (change-settings! engine s '((cache . off) (branch-summary . #f)))
    (say engine s "four")
    (check-equal? #f (request-cache (last-request script)))
    (let-values ([(moved messages) (move! engine s (said-id engine s "four"))]) (check-equal? 'now moved))))

(test "a * in a pattern stands for any text"
  (for-each
    (lambda (pattern text matches) (check-equal? matches (matches? pattern text)))
    '("" "*" "git push*" "git push*" "*.ss" "a*b*c" "a*b*c" "a" "**" "ab*")
    '("" "" "git push -f" "git pull" "x.ss.ss" "a-bb-b-c" "a-c-b" "ab" "x" "a")
    '(#t #t #t #f #t #t #f #f #t #f)))

;;; ---------------------------------------------------------------- making room

(define long (make-string 3000 #\a))
(define talk '(("one" ((call "echo")) "first") ("two" "second") ("three" ((call "echo")) "third")))

(define (with-window size add)
  (lambda ()
    (let* ([folder (new-folder)] [path (path-join folder "models.json")])
      (call-with-output-file path
        (lambda (out) (display (json->string `(("scripted" ("small" ("window" . ,size))))) out)))
      (read-models! path)
      (remove-folder folder))
    (set-default-settings! '((model . "small")))
    (add)))
(define (whys engine s) (map (lambda (b) (get b "why")) (bodies engine s "context-opened")))

(test "a provider's plugin says which models it has, and their windows count"
  (with-script (script engine s) talk
    ((with-window 1000 echo)
     (lambda ()
       (set-default-settings! '((provider . "theirs")))
       (register-provider! "theirs" (script-provider script)
         '(((name . "small") (window . 40) (efforts low high)) ((name . "other") (efforts))))))
    (define (models-of name) (filter (lambda (m) (equal? (get m "provider") name)) (known-models (engine-registry engine))))
    (check-equal?
      '((("provider" . "theirs") ("name" . "small") ("window" . 40) ("efforts" . #("low" "high")))
        (("provider" . "theirs") ("name" . "other") ("efforts" . #())))
      (models-of "theirs"))
    (change-settings! engine s '((compaction-share . 1/4)))
    (say engine s "one" "two")
    (check (member "compaction" (whys engine s)))
    (check-equal? '(40 1000 #f)
      (map (lambda (provider model) (window-of (engine-registry engine) provider model)) '("theirs" "scripted" "none") '("small" "small" "small")))
    (call-with-registry (engine-registry engine)
      (lambda ()
        (for-each
          (lambda (wrong) (check-raises assertion-violation? (register-provider! "bad" (script-provider script) wrong)))
          '(((window . 1)) (((window . 1))) (((name . "a") (window . "1"))) (((name . "a") (price . 1))) ("a") #t))
        ;; What it leaves out is as chez-ai has it.
        (register-provider! "known" (anthropic (fixed-key "k")) '(((name . "claude-haiku-5-5")) ((name . "claude-opus-5-6") (window . 7))))))
    (check-equal? '(#t 7 #t)
      (let ([found (models-of "known")])
        (list (> (get (car found) "window") 7) (get (cadr found) "window") (> (vector-length (get (cadr found) "efforts")) 0))))))

;; The script says that each request had 18 tokens.
(test "room is made before the window is full, unless the user wants none made"
  (for-each
    (lambda (size settings expected)
      (with-script (script engine s) talk ((with-window size echo))
        (change-settings! engine s settings)
        (say engine s "one" "two")
        (check-equal? expected (cdr (whys engine s)))
        (check-equal? "second" (last-reply engine s))
        (check (for-all (lambda (b) (equal? (get b "reason") "done")) (bodies engine s "turn-ended")))))
    '(19 40 40 19) '(() () ((compaction-share . 1/4)) ((compaction . off)))
    '(("compaction" "compaction" "compaction") () ("compaction" "compaction" "compaction") ())))

(test "room that cannot be made is not missed until the vendor refuses"
  (let ([script (make-script talk '((fail bad-request "no" #f)))])
    (call-with-test-engine (scripted-plugins script (with-window 19 echo))
      (lambda (engine s)
        (say engine s "one" "two")
        (check-equal? "second" (last-reply engine s))
        (check-equal? '("done" "done") (map (lambda (b) (get b "reason")) (bodies engine s "turn-ended")))
        (check-equal? '("start") (whys engine s))))))

(test "a summary can have its own words, and another model"
  (with-script (script engine s) talk (echo)
    (say engine s "one" "two" "three")
    (change-settings! engine s '((compaction-model . "cheap")))
    (compact! engine s "Keep the names.")
    (wait engine s)
    (check-equal? "cheap" (get (last-asked engine s) "model"))
    (check (contains? (car (shown (last-request script))) "Keep the names."))
    (check-equal? "compaction" (car (reverse (whys engine s))))))

(test "settings are read as they are written in Scheme, and wrong ones named"
  (check-equal?
    '(("rules" . #((("action" . "edit") ("effect" . "deny"))
                   (("action" . "bash") ("pattern" . "git push*") ("effect" . "ask"))))
      ("tools" . #()) ("metadata" ("a" . 1)))
    (settings->json '((rules (edit deny) (bash "git push*" ask)) (tools) (metadata ("a" . 1)))))
  (for-each
    (lambda (settings what)
      (check (contains? (settings-problem (settings->json settings) (known-settings 'session '()) values values values) what)))
    '(((colour . "red")) ((steps . 0)) ((rules (edit maybe))) ((compaction-share . 2)) ((agent . ((text . "x")))))
    '("no setting named \"colour\"" "not a value for steps" "not a value for rules" "for compaction-share" "for agent")))

(test "the configuration's agent counts until another is chosen, and what is chosen by hand before it"
  (with-script (script engine s) '()
    ((agent "main" '(text . "Do it.") '(effort . high)) (agent "other" '(text . "Another."))
     (lambda () (set-default-settings! '((agent . "main")))))
    (check-equal? "main" (get (session-state engine s) "agent"))
    (change-settings! engine s '((effort . low)))
    (say engine s "a")
    (check-equal? '("Do it.") (request-system (last-request script)))
    (check-equal? '("main" "low") (list (get (session-state engine s) "agent") (get (last-asked engine s) "effort")))
    (change-settings! engine s '((agent . "other")))
    (check-equal? "other" (get (session-state engine s) "agent"))
    (change-settings! engine s '((agent . #f)))
    (check-equal? "main" (get (session-state engine s) "agent"))))

(test "one field of an agent is changed whoever defined it, and an agent that cannot be used says why"
  (with-script (script engine s) '()
    ((lambda () (change-agent "a" [model "mine"] [steps #f]) (define-agent "a" [model "theirs"] [steps 3] [text "Text."])
       (register-agent! "bad" '((problem . "line 2 is wrong")))))
    (change-settings! engine s '((agent . "a")))
    (check-equal? '("mine" #f) (list (now engine s "model") (now engine s "steps")))
    (check (contains? (guard (c [#t (condition-text c)]) (change-settings! engine s '((agent . "bad")))) "line 2 is wrong"))))

(test "words that are added or taken away while a session goes on are told, once, and those of a message only for its turn"
  (with-script (script engine s) '() ((agent "a" '(text . "Do it.")))
    (change-settings! engine s '((agent . "a")))
    (say engine s "one")
    (change-settings! engine s '((prompt . "In French.")))
    (say engine s "two" "three")
    (check-equal? '((told "In French.")) (told script))
    (send-with engine s "four" '((prompt . "In Greek.")))
    (wait engine s)
    (check (contains? (cadr (cadr (told script))) "In Greek."))
    (change-settings! engine s '((prompt . #f)))
    (say engine s "five")
    (check-equal? 3 (length (told script)))
    (check (contains? (cadr (caddr (told script))) "no longer holds"))
    (check-equal? 1 (count-of "context-opened" engine s))))

;;; ---------------------------------------------------------------- those of plugins

(define (number-below n) (lambda (x) (and (number? x) (< x n))))

(test "a plugin's setting is known where it says, checked there, and read like Chai's own"
  (let ([seen '()])
    (with-script (script engine s) '()
      ((lambda () (register-setting! 'distance '(session agent message) (number-below 10)) (register-setting! "place" '(agent) string?)
         (register-hook! 'request "looks" (lambda (session) (set! seen (cons (session-setting session 'distance) seen)) #f))
         (set-default-settings! '((distance . 1))))
       (agent "a" '(distance . 3) '(place . "x")))
      (define (now) (say engine s "x") (car seen))
      (check-equal? 1 (now))
      (change-settings! engine s '((distance . 2)))
      (check-equal? 2 (now))
      (change-settings! engine s '((agent . "a")))
      (check-equal? 3 (now))
      (change-settings! engine s '((distance . 4)))
      (check-equal? 4 (now))
      (send-with engine s "y" '((distance . 5)))
      (wait engine s)
      (check-equal? '(5 4) (list (car seen) (now)))
      (for-each
        (lambda (settings what) (check (contains? (guard (c [#t (condition-text c)]) (change-settings! engine s settings) "it did") what)))
        '(((distance . 12)) ((place . "y")) ((agent . ((name . "b") (distance . 12)))))
        '("12 is not a value for distance" "no setting named \"place\"" "is not a value for agent"))
      (check-raises assertion-violation? (send! engine s "x" 'steer #f '((distance . 1)))))))

(test "an empty list is a list for a plugin's setting too"
  (let ([seen #f])
    (with-script (script engine s) '()
      ((lambda () (register-setting! 'protected '(session agent) vector?) (set-default-settings! '((protected))))
       (agent "a" '(protected))
       (hook 'request "looks" (lambda (session) (set! seen (session-setting session 'protected)) #f)))
      (say engine s "x")
      (check-equal? '#() seen)
      (change-settings! engine s '((protected "a")))
      (change-settings! engine s '((agent . "a")))
      (say engine s "x")
      (check-equal? '#() seen))))

(test "a setting that no message can have is refused in one, and Chai's own names are taken"
  (with-script (script engine s) '()
    ((lambda () (register-setting! 'lasting '(session) boolean?)))
    (change-settings! engine s '((lasting . #t)))
    (check (contains? (guard (c [#t (condition-text c)]) (send-with engine s "x" '((lasting . #t))) "it did") "lasting is not a setting of one message")))
  (for-each
    (lambda (name) (check-raises error? (with-script (script engine s) '() ((lambda () (register-setting! name '(session) values))) (void))))
    '("model" "agent" "description")))

(test "what is of an agent alone does not go on to the agents that it starts"
  (let ([kept #f])
    (with-script (script engine s) '(("go" ((call "starts")) "end"))
      ((lambda () (register-setting! 'place '(agent) string?) (register-setting! 'pace '(session agent) string?)) (agent "a" '(place . "x") '(pace . "slow"))
       (tool "starts"
         (lambda (call)
           (let ([child (create-child-session! call)])
             (set! kept (list (session-setting child 'place) (session-setting child 'pace)))
             (done "x")))))
      (change-settings! engine s '((agent . "a")))
      (say engine s "go")
      (check-equal? '(#f "slow") kept))))
