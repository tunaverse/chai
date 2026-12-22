(library (chai engine settings)
  (export json-value settings->json settings-problem agent-problem mode-problem
    message-settings-problem)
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

  (define (agent? x) (or (word? x) (and (object? x) (not (agent-problem x)))))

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
        (cons "prompt" (one-of "add" "replace")) (cons "skills" words?) (cons "context-files" words?)
        (cons "subagents" words?) (cons "context" (one-of "new" "parent"))
        (cons "hidden" (one-of "user" "models" "both")) (cons "problem" string?))))

  (define of-modes
    (list (cons "name" word?) (cons "description" string?) (cons "rules" rules?) (cons "without-tools" words?)))

  (define of-sessions
    (append shared
      (list (cons "name" string?) (cons "agent" agent?) (cons "prompt" string?)
        (cons "folder" absolute-path?) (cons "folders" paths?) (cons "environment" (object-of string?))
        (cons "steering" (one-of "all" "one-at-a-time"))
        (cons "follow-ups" (one-of "all" "one-at-a-time")) (cons "compaction" (one-of "on" "off"))
        (cons "compaction-share" share?) (cons "compaction-keep" count?) (cons "compaction-model" word?)
        (cons "compaction-instructions" string?) (cons "branch-summary" (one-of "on" "off"))
        (cons "cache" (one-of "on" "long" "off")) (cons "command-time" amount?) (cons "unattended" boolean?)
        (cons "archived" boolean?) (cons "metadata" object?) (cons "plugins" object?))))

  ;; What is of the session as such, and not of how one turn runs.
  (define not-of-a-message
    '("name" "agent" "folder" "folders" "environment" "archived" "metadata" "plugins"))

  ;; Why a message sent as MODE cannot have SETTINGS for the turn it begins, or
  ;; #f.
  (define (message-settings-problem mode settings)
    (cond
      [(null? settings) #f]
      [(string=? mode "steer") "a steer joins a turn, and so has no settings of its own"]
      [(exists (lambda (s) (and (member (car s) not-of-a-message) (car s))) settings)
       => (lambda (name) (format "~a is not a setting of one message" name))]
      [else #f]))

  (define lists '("tools" "without-tools" "rules" "folders" "skills" "context-files" "subagents"))

  (define (settings->json settings)
    (define (setting->json s)
      (let ([name (json-value (car s))])
        (cons name
          (cond
            [(and (null? (cdr s)) (member name lists)) '#()]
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

  (define (agent-problem definition)
    (or (problem-in definition of-agents "field of an agent")
        (and (not (json-ref definition "name")) "an agent has a name")))

  (define (mode-problem definition) (problem-in definition of-modes "field of a mode"))

  ;; What finds a provider, an agent and a mode takes a name, and gives #f when
  ;; there is none.
  (define (settings-problem settings find-provider find-agent find-mode)
    (define (missing name find what)
      (let ([value (json-ref settings name)])
        (and (string? value) (not (find value)) (format "there is no ~a named ~s" what value))))
    (define (broken-agent)
      (let* ([name (json-ref settings "agent")] [found (and (string? name) (find-agent name))]
             [problem (and (pair? found) (json-ref found "problem"))])
        (and problem (format "the agent ~s cannot be used: ~a" name problem))))
    (or (problem-in settings of-sessions "setting") (missing "provider" find-provider "provider")
        (missing "agent" find-agent "agent") (missing "mode" find-mode "mode") (broken-agent))))
