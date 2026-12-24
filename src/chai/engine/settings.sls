(library (chai engine settings)
  (export json-value settings->json settings-problem agent-problem mode-problem rules-problem models-problem as-strict? stopping-rules
    message-settings-problem known-settings own-setting? make-declared declared-of declared-scopes)
  (import (chezscheme) (json) (chai engine json) (chai engine system))

  ;; What a plugin's author writes, as it is saved: symbols are texts, and
  ;; lists are vectors, unless they are pairs of a name and a value.
  (define (json-value x)
    (cond
      [(symbol? x) (if (eq? x 'null) x (symbol->string x))]
      [(null? x) x]
      [(and (list? x) (for-all named? x)) (map (lambda (e) (cons (json-value (car e)) (json-value (cdr e)))) x)]
      [(list? x) (list->vector (map json-value x))]
      [(vector? x) (vector-map json-value x)]
      [(and (number? x) (exact? x) (not (integer? x))) (inexact x)]
      [else x]))
  (define (named? e) (and (pair? e) (or (symbol? (car e)) (string? (car e)))))

  (define (word? x) (and (string? x) (not (string=? x ""))))
  (define (count? x) (and (fixnum? x) (fx> x 0)))
  (define (amount? x) (and (real? x) (> x 0)))
  (define (share? x) (and (real? x) (< 0 x 1)))
  (define (words? x) (or (null? x) (and (vector? x) (for-all word? (vector->list x)))))
  (define (paths? x) (or (null? x) (and (vector? x) (for-all absolute-path? (vector->list x)))))
  (define (one-of . words) (lambda (x) (and (member x words) #t)))
  (define (object? x)
    (or (null? x)
        (and (pair? x) (for-all (lambda (e) (and (pair? e) (word? (car e)))) x)
             (guard (c [(json-error? c) #f]) (json->string x) #t))))
  (define (object-of valid?)
    (lambda (x) (and (object? x) (for-all (lambda (e) (valid? (cdr e))) x))))

  (define (rule? x)
    (and (object? x) (word? (json-ref x "action")) (or (not (json-ref x "pattern")) (string? (json-ref x "pattern")))
         (member (json-ref x "effect") '("allow" "ask" "deny"))
         (null? (without-fields x '("action" "pattern" "effect")))))
  (define (rules? x) (or (null? x) (and (vector? x) (for-all rule? (vector->list x)) #t)))

  ;; (ACTION EFFECT) or (ACTION PATTERN EFFECT) each.
  (define (rules->json x)
    (define (rule x)
      (if (and (list? x) (memv (length x) '(2 3)))
          (object (field "action" (json-value (car x)))
            (if (null? (cddr x)) '() (field "pattern" (cadr x)))
            (field "effect" (json-value (car (last-pair x)))))
          x))
    (if (list? x) (list->vector (map rule x)) x))

  ;; A setting that a plugin has. of: session, agent and message, those of them
  ;; that can have it.
  (define-record-type declared (nongenerative) (sealed #t) (fields name of valid?))
  (define declared-scopes '(session agent message))
  ;; Each with its name, as the tables here.
  (define (declared-for scope declared)
    (map (lambda (d) (cons (declared-name d) (lambda (x) (guard (c [#t #f]) ((declared-valid? d) x)))))
         (filter (lambda (d) (memq scope (declared-of d))) declared)))

  ;; An agent and a session can both have these.
  (define shared
    (list (cons "provider" word?) (cons "model" word?) (cons "effort" word?) (cons "max-output" count?)
      (cons "mode" word?) (cons "tools" words?) (cons "without-tools" words?) (cons "rules" rules?)
      (cons "steps" count?) (cons "minutes" amount?) (cons "cost" amount?)))

  ;; Its model can be several, each PROVIDER/MODEL, of which the first that
  ;; can be asked is taken.
  (define of-agents
    (append (list (cons "model" (lambda (x) (or (word? x) (and (pair? (items x)) (words? x)))))) shared
      (list (cons "name" word?) (cons "description" string?) (cons "text" string?)
        (cons "prompt" (one-of "add" "replace")) (cons "context" (one-of "new" "parent"))
        (cons "hidden" (one-of "user" "models" "both")) (cons "problem" string?))))

  (define of-modes
    (list (cons "name" word?) (cons "description" string?) (cons "rules" rules?) (cons "without-tools" words?)))

  (define of-sessions
    (append shared
      (list (cons "name" string?) (cons "prompt" string?)
        (cons "folder" absolute-path?) (cons "folders" paths?) (cons "environment" (object-of string?))
        (cons "steering" (one-of "all" "one-at-a-time"))
        (cons "follow-ups" (one-of "all" "one-at-a-time")) (cons "compaction" (one-of "on" "off"))
        (cons "compaction-share" share?) (cons "compaction-model" word?)
        (cons "compaction-instructions" string?) (cons "branch-summary" (one-of "on" "off"))
        (cons "cache" (one-of "on" "long" "off")) (cons "unattended" boolean?)
        (cons "archived" boolean?) (cons "metadata" object?) (cons "plugins" object?))))

  ;; What is of the session as such, and not of how one turn runs.
  (define not-of-a-message
    '("name" "agent" "folder" "folders" "environment" "archived" "metadata" "plugins"))

  ;; Those that a SCOPE, session or message, can have, DECLARED by plugins among
  ;; them: (NAME . what says whether a value is one of it) each.
  (define (known-settings scope declared)
    (define (agent? x) (or (word? x) (and (object? x) (not (agent-problem x declared)))))
    (append
      (if (eq? scope 'message)
          (remp (lambda (s) (member (car s) not-of-a-message)) of-sessions)
          (cons (cons "agent" agent?) of-sessions))
      (declared-for scope declared)))

  (define (own-setting? name)
    (or (assoc name of-sessions) (assoc name of-agents) (member name not-of-a-message)))

  ;; Why a message sent as MODE cannot have SETTINGS for the turn it begins, or
  ;; #f. Whether their values are right is for settings-problem.
  (define (message-settings-problem mode settings declared)
    (define (only-of-sessions? s)
      (and (not (assoc (car s) (known-settings 'message declared))) (assoc (car s) (known-settings 'session declared))))
    (cond
      [(null? settings) #f]
      [(string=? mode "steer") "a steer joins a turn, and so has no settings of its own"]
      [(find only-of-sessions? settings) => (lambda (s) (format "~a is not a setting of one message" (car s)))]
      [else #f]))

  (define objects '("agent" "environment" "metadata" "plugins"))

  (define (settings->json settings)
    (define (setting->json s)
      (let ([name (json-value (car s))])
        (cons name
          (cond
            ;; Scheme writes an empty list and an empty object in one way.
            [(and (null? (cdr s)) (not (member name objects))) '#()]
            [(and (string=? name "rules") (list? (cdr s))) (rules->json (cdr s))]
            [(and (string=? name "agent") (pair? (cdr s))) (settings->json (cdr s))]
            [else (json-value (cdr s))]))))
    (and (list? settings) (for-all named? settings) (map setting->json settings)))

  (define (problem-in values known what)
    (exists
      (lambda (s)
        (let ([valid? (assoc (car s) known)])
          (cond
            [(not valid?) (format "there is no ~a named ~s" what (car s))]
            [(or (memq (cdr s) '(#f null)) ((cdr valid?) (cdr s))) #f]
            [else (format "~s is not a value for ~a" (cdr s) (car s))])))
      values))

  (define (agent-problem definition declared)
    (or (problem-in definition (append of-agents (declared-for 'agent declared)) "field of an agent")
        (and (not (json-ref definition "name")) "an agent has a name")))

  (define (mode-problem definition) (problem-in definition of-modes "field of a mode"))
  (define (rules-problem rules) (problem-in (list (cons "rules" rules)) of-sessions "setting"))

  (define (stopping-rules rules) (filter (lambda (rule) (not (equal? (json-ref rule "effect") "allow"))) (items rules)))

  ;; Whether MODE stops all that UNDER does, as far as this shows without a
  ;; call to judge. The last rule that matches counts, so one of MODE that is
  ;; weaker than what UNDER has could undo another before it.
  (define (as-strict? mode under)
    (define rules (items (json-ref mode "rules")))
    (define stopping (stopping-rules (json-ref under "rules")))
    (define (weaker? rule)
      (exists
        (lambda (s) (not (member (json-ref rule "effect") (if (equal? (json-ref s "effect") "ask") '("ask" "deny") '("deny")))))
        stopping))
    (define (covered? s)
      (exists
        (lambda (rule)
          (and (equal? (json-ref rule "action") (json-ref s "action"))
               (member (json-ref rule "pattern") (list #f "*" (json-ref s "pattern")))))
        rules))
    (and (or (equal? rules (items (json-ref under "rules")))
             (and (not (exists weaker? rules)) (for-all covered? stopping)))
         (for-all (lambda (name) (member name (items (json-ref mode "without-tools")))) (items (json-ref under "without-tools")))
         #t))

  ;; What a provider's author says of its models.
  (define (models-problem models)
    (define of-models (list (cons "name" word?) (cons "window" count?) (cons "efforts" words?)))
    (define (problem model)
      (cond
        [(not (object? model)) "a model is a list of name, window and efforts with their values"]
        [(problem-in model of-models "field of a model") => values]
        [(not (json-ref model "name")) "a model has a name"]
        [else #f]))
    (if (vector? models) (exists problem (vector->list models)) "the models are not a list"))

  ;; KNOWN is what known-settings gives. What finds a provider, an agent and a
  ;; mode takes a name, and gives #f when there is none.
  (define (settings-problem settings known find-provider find-agent find-mode)
    (define (missing name find what)
      (let ([value (json-ref settings name)])
        (and (string? value) (not (find value)) (format "there is no ~a named ~s" what value))))
    (define (broken-agent)
      (let* ([name (json-ref settings "agent")] [found (and (string? name) (find-agent name))]
             [problem (and (pair? found) (json-ref found "problem"))])
        (and problem (format "the agent ~s cannot be used: ~a" name problem))))
    (or (problem-in settings known "setting") (missing "provider" find-provider "provider")
        (missing "agent" find-agent "agent") (missing "mode" find-mode "mode") (broken-agent))))
