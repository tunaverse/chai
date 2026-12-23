;;; What a call may do: rules of every source, the mode where none matches,
;;; what the user answered for longer, and the file that keeps his answers for
;;; always.
(library (chai rules)
  (export add-rules! named-rules kept-from)
  (import (chezscheme) (host) (chai plugin) (chai front-matter) (chai paths) (chai shell))

  ;; NAMED: what a head or a rules file has, "ACTION PATTERN" with allow, ask
  ;; or deny. As settings have them.
  (define (named-rules named)
    (map (lambda (rule)
           (let ([name (car rule)])
             (let loop ([i 0])
               (cond
                 [(= i (string-length name)) (list name (cdr rule))]
                 [(char=? (string-ref name i) #\space)
                  (list (substring name 0 i) (substring name (+ i 1) (string-length name)) (cdr rule))]
                 [else (loop (+ i 1))]))))
         named))
  (define (rule-text rule)
    (let ([pattern (json-ref rule "pattern")] [action (json-ref rule "action")])
      (if pattern (string-append action " " pattern) action)))

  ;;; ---------------------------------------------------------------- what a call touches

  ;; hit? and covered? take a rule's pattern and the folder where relative ones
  ;; begin. hit? is for rules that forbid or ask, and is true of any way to
  ;; read the subject; covered? is for those that let through, and must be
  ;; sure. whole: the line that a command is part of, or #f. clear? is false of
  ;; a command that cannot be split. guarded?: whether each change is a
  ;; question of its own.
  (define-record-type subject (nongenerative) (sealed #t)
    (fields action text whole pattern clear? guarded? hit? covered?))

  (define (star-in text)
    (let loop ([i 0]) (cond [(= i (string-length text)) #f] [(char=? (string-ref text i) #\*) i] [else (loop (+ i 1))])))

  (define (ends-with? text end)
    (let ([n (string-length text)] [m (string-length end)])
      (and (>= n m) (string=? (substring text (- n m) n) end))))

  ;; "git status *" also stands for the command without more words.
  (define (command-matches? pattern text)
    (or (matches? pattern text)
        (and (ends-with? pattern " *") (string=? text (substring pattern 0 (- (string-length pattern) 2))))))

  (define (command-subjects action text)
    (define (subject-of part)
      (define (covered? pattern folder)
        (if (part-fixed? part)
            (or (string=? pattern "*") (string=? pattern (part-text part)))
            (exists (lambda (text) (command-matches? pattern text)) (list-head (part-readings part) 2))))
      (make-subject action (part-text part) text (part-pattern part) #t #f
        (lambda (pattern folder) (exists (lambda (text) (command-matches? pattern text)) (part-readings part)))
        covered?))
    (cond
      [(command-parts text) => (lambda (parts) (map subject-of parts))]
      [else
       (list
         (make-subject action text text #f #f #f (lambda (pattern folder) (command-matches? pattern text))
           (lambda (pattern folder) (or (string=? pattern "*") (string=? pattern text)))))]))

  ;; What changes one of these can change what Chai runs, or lets run.
  (define (of-chai? path settings-folder)
    (or (within? path settings-folder) (exists (lambda (f) (string=? (path-last f) ".chai")) (folders-to path))))

  ;; A yes for longer covers the folder of the work that the path is in, and
  ;; outside of those the path alone.
  (define (path-subject call action given settings-folder)
    (define path (path-for call given))
    (define home (home-of (call-environment call)))
    (define others (map plain-path (texts (session-setting (call-session call) 'folders))))
    (define real (real-path path))
    (define readings (if (string=? path real) (list path) (list path real)))
    (define guarded?
      (and (not (call-trait call 'reads-only)) (exists (lambda (path) (of-chai? path settings-folder)) readings)))
    (define pattern
      (let ([folder (find (lambda (folder) (within? path folder)) (cons (call-folder call) others))])
        (and (not guarded?) (not (star-in (or folder path))) (if folder (in-folder folder "*") path))))
    ;; The folder that a pattern begins with can be a link too.
    (define (forms pattern folder)
      (define whole (expanded-path pattern folder home))
      (cond
        [(eqv? (star-in pattern) 0) (list pattern)]
        [(star-in whole)
         => (lambda (star)
              (let* ([from (let loop ([i star]) (if (char=? (string-ref whole (- i 1)) #\/) i (loop (- i 1))))]
                     [before (plain-path (substring whole 0 from))] [rest (substring whole from (string-length whole))])
                (list (in-folder before rest) (in-folder (real-path before) rest))))]
        [else (list (plain-path whole) (real-path (plain-path whole)))]))
    (define (one-of? patterns)
      (lambda (path)
        (exists (lambda (pattern) (or (matches? pattern path) (matches? pattern (string-append path "/")))) patterns)))
    (make-subject action path #f pattern #t guarded?
      (lambda (pattern folder) (exists (one-of? (forms pattern folder)) readings))
      (lambda (pattern folder)
        (and (not (and guarded? (star-in pattern))) (for-all (one-of? (forms pattern folder)) readings)))))

  (define (name-subject action name)
    (define (same? pattern folder) (matches? pattern name))
    (make-subject action name #f (if (string=? name "") "*" name) #t #f same? same?))

  (define (texts value)
    (cond [(string? value) (list value)] [(vector? value) (filter string? (vector->list value))] [else '()]))

  (define (action-of call)
    (let ([touches (call-trait call 'touches)]) (if touches (json-ref touches "action") (call-name call))))

  (define (subjects-of call settings-folder)
    (define touches (call-trait call 'touches))
    (define (each kind make)
      (apply append
        (map (lambda (argument) (make (texts (call-argument call argument))))
             (vector->list (or (json-ref touches kind) '#())))))
    (define action (action-of call))
    (define found
      (append
        (each "commands" (lambda (commands) (apply append (map (lambda (text) (command-subjects action text)) commands))))
        ;; Without a path a tool is about the session's folder.
        (each "paths"
          (lambda (paths)
            (map (lambda (path) (path-subject call action path settings-folder)) (if (null? paths) '("") paths))))
        (each "names" (lambda (names) (map (lambda (name) (name-subject action name)) names)))))
    (if (null? found) (list (name-subject action "")) found))

  ;;; ---------------------------------------------------------------- judging

  ;; A rule's action is a tool's action or name, or change, for every tool that
  ;; does not say that it only reads.
  (define (of-action? rule touched call)
    (let ([action (json-ref rule "action")])
      (or (matches? action touched) (matches? action (call-name call))
          (and (string=? action "change") (not (call-trait call 'reads-only))))))
  (define (effect rule) (json-ref rule "effect"))

  (define (last-match rules folder subject call)
    (find
      (lambda (rule)
        (and (of-action? rule (subject-action subject) call)
             ((if (string=? (effect rule) "allow") (subject-covered? subject) (subject-hit? subject))
              (or (json-ref rule "pattern") "*") folder)))
      (reverse rules)))

  ;; effect: allow, ask or deny. from: whose rule it is. by-mode?: whether only
  ;; the mode has it.
  (define-record-type saying (nongenerative) (sealed #t) (fields subject effect rule from by-mode?))

  ;; What a session has to judge by; read once for all that a call touches.
  (define-record-type standing (nongenerative) (sealed #t) (fields sources mode folder))
  (define (standing-of session) (make-standing (session-rules session) (session-mode session) (session-folder session)))

  ;; All that has a say on SUBJECT in a session. Of a source only its last match
  ;; counts; the defaults only where the user has none; and the mode only
  ;; where no rule matches, but for what it forbids.
  (define (sayings standing subject call)
    (define (pattern-that-stops rule)
      (and (of-action? rule (subject-action subject) call) (not (string=? (effect rule) "allow")) (json-ref rule "pattern")))
    (define by-rules
      (apply append
        (map (lambda (source)
               (define rules (cdddr source))
               (define (say effect rule) (cons (car source) (make-saying subject effect rule (cadr source) #f)))
               (define match (last-match rules (caddr source) subject call))
               ;; Nothing tells whether a rule about commands is about this one.
               (define unsure (and (not (subject-clear? subject)) (find pattern-that-stops rules)))
               (append (if match (list (say (effect match) match)) '()) (if unsure (list (say "ask" unsure)) '())))
             (standing-sources standing))))
    (define users? (exists (lambda (s) (memq (car s) '(user session message))) by-rules))
    (define counting (map cdr (if users? (remp (lambda (s) (eq? (car s) 'default)) by-rules) by-rules)))
    (define mode (standing-mode standing))
    (define match (and mode (last-match (mode-rules mode) (standing-folder standing) subject call)))
    (if (and match (or (null? counting) (string=? (effect match) "deny")))
        (append counting
          (list (make-saying subject (effect match) match (string-append "the mode " (json-ref mode "name")) #t)))
        counting))

  (define (mode-rules mode) (vector->list (or (json-ref mode "rules") '#())))

  (define (session-line session)
    (let ([parent (session-parent session)]) (cons session (if parent (session-line parent) '()))))

  (define (answered? answers subject folder)
    (exists
      (lambda (answer)
        (and (not (subject-guarded? subject)) (equal? (json-ref answer "action") (subject-action subject))
             (or (member (subject-text subject) (texts (json-ref answer "resources")))
                 (exists (lambda (pattern) ((subject-covered? subject) pattern folder)) (texts (json-ref answer "patterns"))))))
      answers))

  (define (rule-record s)
    (append (saying-rule s) (list (cons "from" (saying-from s)))))

  (define (described subject)
    (if (string=? (subject-text subject) "")
        (subject-action subject)
        (string-append (subject-action subject) " " (subject-text subject))))

  (define (distinct items)
    (fold-right (lambda (item kept) (cons item (remove item kept))) '() items))

  ;; #f when nothing is said of it. A session that another one's call began
  ;; has all that stops that one, as it is now.
  (define (judged call settings-folder)
    (define session (call-session call))
    (define line (session-line session))
    (define standings (map standing-of line))
    (define answers (apply append (map session-answers line)))
    (define unknown-mode
      (find (lambda (mode) (and mode (not (json-ref mode "rules")))) (map standing-mode standings)))
    (define all
      (apply append
        (map (lambda (subject) (apply append (map (lambda (standing) (sayings standing subject call)) standings)))
             (subjects-of call settings-folder))))
    (define (those wanted) (filter (lambda (s) (string=? (saying-effect s) wanted)) all))
    (define denied (those "deny"))
    (define asking
      (remp (lambda (s) (answered? answers (saying-subject s) (session-folder session))) (those "ask")))
    (define allowed (those "allow"))
    (cond
      [unknown-mode (deny (format "There is no mode named ~a, so nothing may run." (json-ref unknown-mode "name")))]
      [(pair? denied) (deny (refusal (car denied)))]
      [(pair? asking)
       (question call (distinct (map saying-subject asking)) (find (lambda (s) (not (saying-by-mode? s))) asking))]
      [(pair? allowed) (allowed-by (rule-record (car allowed)))]
      [else #f]))

  ;; What tells of a file that it may not be shown by CALL, which reads all in
  ;; a folder: a rule forbids it, or would ask first. #f when no rule does.
  (define (kept-from call)
    (define line (session-line (call-session call)))
    (define standings (map standing-of line))
    (define answers (apply append (map session-answers line)))
    (define action (action-of call))
    (define (stops? rule) (and (of-action? rule action call) (not (string=? (effect rule) "allow"))))
    (define (any-stops? standing)
      (or (exists (lambda (source) (exists stops? (cdddr source))) (standing-sources standing))
          (and (standing-mode standing) (exists stops? (mode-rules (standing-mode standing))))))
    (and (exists any-stops? standings)
         (lambda (path)
           (define subject (path-subject call action path "/"))
           (exists
             (lambda (s)
               (or (string=? (saying-effect s) "deny")
                   (and (string=? (saying-effect s) "ask") (not (answered? answers subject (call-folder call))))))
             (apply append (map (lambda (standing) (sayings standing subject call)) standings))))))

  (define (refusal s)
    (define what (described (saying-subject s)))
    (if (saying-by-mode? s)
        (format "~a does not allow this: ~a" (capital (saying-from s)) what)
        (format "The rule \"~a\" of ~a does not allow this: ~a" (rule-text (saying-rule s)) (saying-from s) what)))

  (define (capital text)
    (string-append (string (char-upcase (string-ref text 0))) (substring text 1 (string-length text))))

  ;; What is asked about: a line whole, as its parts do not say how they are
  ;; joined, and then those of them that need the yes.
  (define (asked-about subjects)
    (define (in-line whole) (filter (lambda (s) (equal? (subject-whole s) whole)) subjects))
    (define (line-text whole)
      (define parts (in-line whole))
      (string-append (subject-action (car parts)) " " whole
        (if (= (length parts) (length (or (command-parts whole) parts)))
            ""
            (apply string-append "\nOf this, what needs your yes:" (map (lambda (s) (string-append "\n  " (subject-text s))) parts)))))
    (define texts
      (append (map line-text (distinct (filter values (map subject-whole subjects))))
        (map described (remp subject-whole subjects))))
    (fold-left (lambda (all text) (string-append all "\n" text)) (car texts) (cdr texts)))

  ;; BY-RULE is what a rule says that asks, or #f when only the mode does.
  ;; Always is offered only then, as a rule saved could not lift the other.
  (define (question call subjects by-rule)
    (define patterns (map subject-pattern subjects))
    (define action (subject-action (car subjects)))
    (define guarded? (exists subject-guarded? subjects))
    (define (the-rule pattern) (list (cons "action" action) (cons "pattern" pattern) (cons "effect" "allow")))
    (ask
      (string-append (asked-about subjects)
        (if by-rule
            (format "\nThe rule \"~a\" of ~a asks about this." (rule-text (saying-rule by-rule)) (saying-from by-rule))
            "")
        (if guarded? "\nThis can change what Chai runs, or lets run, so each such change is asked about." ""))
      (append
        (list (cons "action" action))
        ;; Without these an answer can only be for once.
        (if guarded?
            '()
            (list (cons "resources" (list->vector (remove "" (map subject-text subjects))))
              (cons "patterns" (list->vector (distinct (filter values patterns))))))
        (if by-rule (list (cons "rule" (rule-record by-rule))) '())
        (if (and (not by-rule) (for-all values patterns))
            (list
              (cons "proposed"
                (list (cons "folder" (project-of (call-folder call)))
                  (cons "rules" (list->vector (map the-rule (distinct patterns)))))))
            '()))))

  ;; The nearest folder that is a repository or has files for Chai.
  (define (project-of folder)
    (or (find
          (lambda (folder) (exists (lambda (name) (file-exists? (in-folder folder name))) '(".git" ".chai")))
          (reverse (folders-to folder)))
        folder))

  ;;; ---------------------------------------------------------------- answers for always

  ;; The folders with their rules in the TEXT of such a file, each (FOLDER NAMED
  ;; ...), as it has them.
  (define (allowed-in text)
    (define (numbered text)
      (call-with-port (open-input-string text)
        (lambda (in)
          (let loop ([n 1] [found '()])
            (let ([line (get-line in)]) (if (eof-object? line) (reverse found) (loop (+ n 1) (cons (cons n line) found))))))))
    (define (wrong n line) (error #f (format "line ~a: ~s is no name with a value" n line)))
    (map (lambda (entry)
           (let ([rules (entry-value (cdr entry))])
             (unless (list? rules) (error #f (format "~a has no rules" (car entry))))
             (cons (car entry) rules)))
         (named-entries (numbered text) wrong)))
  (define (read-allowed path) (allowed-in (file-text path)))

  ;; Gives, for a session's folder, the rules that hold there.
  (define (allowed-source path home)
    (define read (cons #f '()))   ; its stamp, and (FOLDER . registrations) ...
    (define (reading)
      (map (lambda (entry)
             (define folder (plain-path (expanded-path (car entry) "/" home)))
             (cons folder
               (registrations "allowed.rules" folder
                 (lambda () (set-default-settings! (list (cons 'rules (named-rules (cdr entry)))))))))
           (read-allowed path)))
    (lambda (folder)
      (let ([now (file-stamp path)])
        (unless (equal? now (car read))
          (set! read
            (cons now
              (if now
                  (guard (c [#t (error #f (format "~a cannot be used: ~a" path (condition-text c)))]) (reading))
                  '()))))
        (map cdr (filter (lambda (r) (within? folder (car r))) (cdr read))))))

  (define (quoted text)
    (call-with-string-output-port
      (lambda (out)
        (put-char out #\")
        (string-for-each
          (lambda (c)
            (case c
              [(#\" #\\) (put-char out #\\) (put-char out c)]
              [(#\newline) (put-string out "\\n")]
              [(#\tab) (put-string out "\\t")]
              [else (put-char out c)]))
          text)
        (put-char out #\"))))

  ;; A new file takes the old one's place, at the end of any links, as people
  ;; keep such files elsewhere.
  (define (write-file! path text)
    (let* ([real (real-path path)] [new (string-append real ".new")])
      (call-with-port (open-file-output-port new (file-options no-fail) (buffer-mode block) (make-transcoder (utf-8-codec) (eol-style none)))
        (lambda (out)
          (put-string out text)
          (flush-output-port out)
          (host-sync-file! (port-file-descriptor out))))
      (rename-file new real)))

  (define heading "# What you answered \"always\" to, by project. You can change this file.\n")

  ;; Adds the rules that are not there yet, and leaves the rest of the file as
  ;; its user wrote it. What he wrote last can be a form that no line can be
  ;; added to, so the new text is read back before it is kept.
  (define (save-allowed! path home proposed)
    (define folder (json-ref proposed "folder"))
    (define text (if (file-exists? path) (file-text path) heading))
    (define (folder-of entry) (plain-path (expanded-path (car entry) "/" home)))
    (define entries (if (file-exists? path) (read-allowed path) '()))
    (define there (apply append (map cdr (filter (lambda (entry) (string=? (folder-of entry) folder)) entries))))
    (define last-there? (and (pair? entries) (string=? (folder-of (car (last-pair entries))) folder)))
    (define new
      (remp (lambda (rule) (equal? (assoc (rule-text rule) there) (cons (rule-text rule) "allow")))
        (vector->list (json-ref proposed "rules"))))
    (define (one-by-one entries)
      (apply append (map (lambda (entry) (map (lambda (rule) (cons (folder-of entry) rule)) (cdr entry))) entries)))
    (define wanted (append (one-by-one entries) (map (lambda (rule) (cons* folder (rule-text rule) "allow")) new)))
    (define (with-new heading)
      (apply string-append text (if (or (string=? text "") (ends-with? text "\n")) "" "\n") heading
        (map (lambda (rule) (string-append "  " (quoted (rule-text rule)) ": allow\n")) new)))
    (define (right? text) (guard (c [#t #f]) (equal? (one-by-one (allowed-in text)) wanted)))
    (unless (null? new)
      (let ([right
             (find right? (append (if last-there? (list (with-new "")) '()) (list (with-new (string-append (quoted folder) ":\n")))))])
        (unless right (error #f (format "nothing can be added to ~a as it is" path)))
        (make-folder! (path-parent path))
        (write-file! path right))))

  ;;; ---------------------------------------------------------------- the plugin

  ;; The answer also settles what else waits in this session and is the same.
  (define (settle-others! session request scope)
    (define (all name of) (texts (json-ref of name)))
    (for-each
      (lambda (other)
        (when (and (equal? (json-ref other "kind") "approval") (not (equal? (json-ref other "id") (json-ref request "id")))
                   (equal? (json-ref other "action") (json-ref request "action")) (json-ref other "resources")
                   (or (string=? scope "session") (not (json-ref other "rule")))
                   (or (equal? (all "resources" other) (all "resources" request))
                       (and (= (length (all "patterns" other)) (length (all "resources" other)))
                            (for-all (lambda (pattern) (member pattern (all "patterns" request))) (all "patterns" other)))))
          ;; It can have its answer by now, or have ended.
          (guard (c [(error? c) (void)]) (answer-approval! session (json-ref other "id") 'allow))))
      (vector->list (json-ref (session-status session) "requests"))))

  (define (hear-answer path home)
    (define mutex (make-mutex))
    (lambda (session request answer)
      (define scope (json-ref answer "scope"))
      (when (and (equal? (json-ref answer "value") "allow") (json-ref request "action") (member scope '("session" "always")))
        (when (string=? scope "always")
          (with-mutex mutex (save-allowed! path home (json-ref request "proposed"))))
        (settle-others! session request scope))
      #f))

  ;; PATH is where answers for always are kept.
  (define (add-rules! path home)
    (register-mode! "allow" '((description . "Everything may run that no rule forbids or asks about.") (rules)))
    (register-mode! "ask" '((description . "Asks before a change or a command.") (rules (change ask))))
    (register-mode! "read-only"
      '((description . "Nothing may be changed, whatever a rule allows, and there is no shell.") (rules (change deny))
        (without-tools "bash")))
    (register-source! "allowed.rules" (allowed-source path home))
    (register-hook! 'tools "modes"
      (lambda (session names)
        (let ([without (apply append (map (lambda (s) (texts (json-ref (or (session-mode s) '()) "without-tools"))) (session-line session)))])
          (remp (lambda (name) (exists (lambda (pattern) (matches? pattern name)) without)) names))))
    (register-hook! 'call "rules" (lambda (call verdict) (judged call (path-parent path))))
    (register-hook! 'answer "rules" (hear-answer path home))
    (set-default-settings! '((mode . "allow")))))
