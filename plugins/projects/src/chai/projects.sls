;;; What a project brings for its own sessions, in .chai and .agents/skills: it
;;; is used once the user trusts the folder.
(library (chai projects)
  (export add-projects! trusted-projects)
  (import (chezscheme) (chai plugin) (chai paths) (chai agents))

  (define (settings-in folder) (in-folder folder ".chai"))
  (define (init-in folder) (in-folder (settings-in folder) "init.ss"))
  (define (agents-folder folder) (in-folder (settings-in folder) "agents"))

  (define (brings-something? folder)
    (exists file-exists? (list (init-in folder) (agents-folder folder) (in-folder folder ".agents/skills"))))

  ;; The projects that a session's folder is in, the nearest first. What is in
  ;; HOME itself is the user's own.
  (define (projects-of folder home)
    (filter (lambda (f) (and (not (string=? f home)) (brings-something? f))) (reverse (folders-to folder))))

  ;;; ---------------------------------------------------------------- its code

  ;; What a project can have Chai run: its init.ss, and each file of its folder
  ;; that one of these names in a text, or that is Scheme in a folder so named.
  ;; Each is (PATH . HASH).
  (define (code-of folder)
    (define (files-named-in bytes)
      (apply append
        (map (lambda (text)
               (let ([path (plain-path (if (char=? (string-ref text 0) #\/) text (in-folder (settings-in folder) text)))])
                 (cond
                   [(or (string=? path folder) (not (within? path folder))) '()]
                   [(file-directory? path) (scheme-files path)]
                   [else (list path)])))
             (texts-in bytes))))
    (let loop ([left (list (init-in folder))] [found '()])
      (cond
        [(null? left) (reverse found)]
        [(or (assoc (car left) found) (not (file-regular? (car left)))) (loop (cdr left) found)]
        [else
         ;; One that cannot be read cannot be run either.
         (let ([bytes (guard (c [(i/o-error? c) (bytevector)]) (file-bytes (car left)))])
           (loop (append (cdr left) (files-named-in bytes)) (cons (cons (car left) (hash-of bytes)) found)))])))

  (define (scheme-files folder)
    (apply append
      (map (lambda (name)
             (let ([path (in-folder folder name)])
               (cond
                 [(member (path-extension name) '("ss" "sls" "scm" "sps" "so")) (list path)]
                 [(and (file-directory? path) (not (file-symbolic-link? path))) (scheme-files path)]
                 [else '()])))
           (sort string<? (directory-list folder)))))

  ;; Those that can be paths, in what can be read of BYTES as Scheme.
  (define (texts-in bytes)
    (define (path? text) (and (< 0 (string-length text) 1000) (not (exists (lambda (c) (memv c '(#\nul #\newline))) (string->list text)))))
    (define (texts datum found)
      (cond
        [(string? datum) (if (path? datum) (cons datum found) found)]
        [(pair? datum) (texts (cdr datum) (texts (car datum) found))]
        [(vector? datum) (fold-right texts found (vector->list datum))]
        [else found]))
    (let ([in (open-bytevector-input-port bytes (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace)))])
      (let loop ([found '()])
        (let ([datum (guard (c [#t (eof-object)]) (read in))])
          (if (eof-object? datum) found (loop (texts datum found)))))))

  ;;; ---------------------------------------------------------------- trust

  (define folders-data "trusted folders")
  (define code-data "trusted code")
  ;; The questions that wait, each with its session, its folder, and the code
  ;; there when it was asked. An answer is about that code, and not about what
  ;; is there by then.
  (define questions-data "trust questions")

  (define mutex (make-mutex))
  (define (kept name) (or (shared-data name) '()))
  (define (keep! name entry value)
    (let ([others (remp (lambda (e) (string=? (car e) entry)) (kept name))])
      (save-shared-data! name (if (eq? value 'null) others (cons (cons entry value) others)))))
  (define (questions) (vector->list (or (shared-data questions-data) '#())))
  (define (question-for? session-id folder)
    (lambda (q) (and (equal? (json-ref q "session") session-id) (equal? (json-ref q "folder") folder))))

  ;; What the user said of FOLDER: yes, no, or #f for nothing. A yes is also
  ;; for what is below. A no is not, or one to a folder such as /tmp would
  ;; leave out all projects in it without a word.
  (define (decided folder)
    (define said (kept folders-data))
    (define nearest (find (lambda (f) (assoc f said)) (reverse (folders-to folder))))
    (cond
      [(not nearest) #f]
      [(eq? (cdr (assoc nearest said)) #t) 'yes]
      [(string=? nearest folder) 'no]
      [else #f]))

  ;; Of CODE, what the user has not said yes to as it is: (PATH . new) or
  ;; (PATH . changed) each. A yes to a folder above is not for code, or whoever
  ;; may write a file there could have it run.
  (define (unknown-code folder code)
    (define known (or (json-ref (kept code-data) folder) '()))
    (map (lambda (c) (cons (car c) (if (json-ref known (car c)) 'changed 'new)))
         (remp (lambda (c) (equal? (json-ref known (car c)) (cdr c))) code)))

  (define (allow! folder code)
    (with-mutex mutex
      (unless (eq? (decided folder) 'yes) (keep! folders-data folder #t))
      (let ([known (or (json-ref (kept code-data) folder) '())])
        (keep! code-data folder (append code (remp (lambda (k) (assoc (car k) code)) known))))))
  (define (refuse! folder) (with-mutex mutex (keep! folders-data folder #f)))
  (define (forget! folder)
    (with-mutex mutex
      (keep! folders-data folder 'null)
      (keep! code-data folder 'null)))

  (define (listed code) (format "~{\n  ~a~}" (map (lambda (c) (if (symbol? (cdr c)) (format "~a (~a)" (car c) (cdr c)) (car c))) code)))
  ;; The first resource is the folder, and the others are the files that a
  ;; client can show before the answer.
  (define (question text folder code) (ask text (list (cons "resources" (list->vector (cons folder (map car code)))))))
  (define (trust-question folder code)
    (question
      (string-append
        (format "Do you trust ~a?\nIts agents, rules, skills and plugins would then be used for sessions there and in all folders below it. A plugin can do whatever you can." folder)
        (if (null? code) "" (string-append "\nThis code would run, so read it first:" (listed code))))
      folder code))
  (define (code-question folder unknown)
    (question
      (format "May this code of ~a run?\nIt can do whatever you can, so read it first. If not, all that the folder brings is left out.~a" folder (listed unknown))
      folder unknown))

  ;; One question for each project, as a folder that holds others can be one
  ;; that its user does not mean. The user can have answered since it was found
  ;; that this is to be asked; but what he said before that, of the same code,
  ;; can have been taken back.
  (define (ask-about! session folder code question)
    (define (needed?) (or (not (decided folder)) (and (eq? (decided folder) 'yes) (pair? (unknown-code folder code)))))
    (define id (session-id session))
    (define name (format "trust ~a ~a" folder (hash-of (string->utf8 (format "~s" code)))))
    (with-mutex mutex
      (save-shared-data! questions-data
        (list->vector
          (cons (list (cons "session" id) (cons "folder" folder) (cons "code" code)) (remp (question-for? id folder) (questions))))))
    (let loop ([n 1])
      (let ([asked (ask! session question (list (cons 'kind 'trust) (cons 'holds #t) (cons 'request (format "~a ~a" name n))))])
        (cond
          ;; It can be on no list any more: what settled the others took it from
          ;; there before it was asked.
          [(not (needed?)) (answer-asked! id folder (if (eq? (decided folder) 'yes) 'allow 'deny) #f)]
          [(answer-to session asked) (loop (+ n 1))]))))

  ;; Those of the sessions that wait for what was said by now, but for the one
  ;; whose question has the id ANSWERED.
  (define (settle! answered)
    (define (answer q)
      (define folder (json-ref q "folder"))
      (case (decided folder)
        [(no) 'deny]
        [(yes) (and (null? (unknown-code folder (or (json-ref q "code") '()))) 'allow)]
        [else #f]))
    (define settled
      (with-mutex mutex
        (let ([all (map (lambda (q) (cons (answer q) q)) (questions))])
          (when (exists car all) (save-shared-data! questions-data (list->vector (map cdr (remp car all)))))
          (filter car all))))
    (for-each
      (lambda (s)
        (define-values (value q) (values (car s) (cdr s)))
        (answer-asked! (json-ref q "session") (json-ref q "folder") value answered))
      settled))
  ;; What a session asks of FOLDER, but for the question with the id ANSWERED.
  (define (answer-asked! session-id folder value answered)
    ;; It can have gone, or have its answer.
    (guard (c [#t (void)])
      (let ([session (session-named session-id)])
        (vector-for-each
          (lambda (r)
            (when (and (equal? (json-ref r "kind") "trust") (not (equal? (json-ref r "id") answered))
                       (equal? (vector-ref (json-ref r "resources") 0) folder))
              (answer-approval! session (json-ref r "id") value)))
          (json-ref (session-status session) "requests")))))

  ;; Only the user can say yes, or this plugin, which passes on what he said in
  ;; another session: one that answers all that waits would have code run that
  ;; he never saw.
  (define (may-allow? origin)
    (or (equal? (json-ref origin "kind") "user")
        (and (equal? (json-ref origin "kind") "plugin") (equal? (json-ref origin "name") "projects"))))

  ;; A yes to what this did not ask is to nothing.
  (define (hear-answer session request answer)
    (define allowed? (equal? (json-ref answer "value") "allow"))
    (cond
      [(not (equal? (json-ref request "kind") "trust")) #f]
      [(and allowed? (not (may-allow? (json-ref answer "origin"))))
       (deny "Only the user can say that a project is trusted.")]
      [else
       (let* ([folder (vector-ref (json-ref request "resources") 0)]
              [asked (find (question-for? (session-id session) folder) (questions))])
         (cond
           [(not allowed?) (refuse! folder)]
           [asked (allow! folder (or (json-ref asked "code") '()))])
         (settle! (json-ref request "id"))
         #f)]))

  ;;; ---------------------------------------------------------------- what it brings

  ;; init: registrations, or what the loading raised, or #f. code: as it was
  ;; then.
  (define-record-type project (nongenerative) (sealed #t) (fields agents (mutable code) (mutable init)))
  (define (loaded? project) (and (project-init project) (not (condition? (project-init project)))))

  ;; Its name can be made up while the code runs, so that no question could
  ;; tell of it.
  (define (check-code folder)
    (lambda (path bytes)
      (let ([path (plain-path (if (char=? (string-ref path 0) #\/) path (in-folder (current-directory) path)))])
        (when (and (or (within? path folder) (within? (real-path path) (real-path folder)))
                   (pair? (unknown-code folder (list (cons path (hash-of bytes))))))
          (error #f (format "it runs ~a, which you were not asked about. Name that file whole in a text of init.ss" path))))))

  (define (load-init folder)
    (guard (c [(condition? c) c] [#t (make-message-condition (condition-text c))])
      (registrations (init-in folder) folder
        (lambda ()
          (parameterize ([source-directories (list (settings-in folder))]) (load-code (init-in folder) (check-code folder)))))))

  ;; The trusted projects that a folder is in, the nearest first; none before
  ;; add-projects!.
  (define in-trusted (lambda (folder) '()))
  (define (trusted-projects folder) (in-trusted folder))

  (define (add-projects! home)
    (define projects (make-hashtable string-hash string=?))
    (define loading (make-mutex))
    (define said '())   ; (SESSION'S ID . TEXT) of each notice
    (define (project-in folder)
      (or (hashtable-ref projects folder #f)
          (let ([new (make-project (agents-in (agents-folder folder) (settings-in folder) folder) '() #f)])
            (hashtable-set! projects folder new)
            new)))
    (define (trusted folder) (filter (lambda (f) (eq? (decided f) 'yes)) (projects-of folder home)))

    ;; Its init.ss is run once, or again after a change when it failed.
    (define (load! folder project)
      (let ([code (code-of folder)])
        (cond
          [(or (null? code) (pair? (unknown-code folder code))) (project-init-set! project #f)]
          [(and (project-init project) (equal? code (project-code project))) (void)]
          [else
           (project-code-set! project code)
           (project-init-set! project (load-init folder))])))
    (define (what-it-brings folder)
      (let ([project
             (with-mutex loading
               (let ([project (project-in folder)])
                 (unless (loaded? project) (load! folder project))
                 project))])
        (when (condition? (project-init project))
          (error #f (format "~a did not load: ~a" (init-in folder) (condition-text (project-init project)))))
        (cons ((project-agents project)) (if (project-init project) (list (project-init project)) '()))))

    ;; What of a trusted project is not run yet.
    (define (code-to-run folder) (if (with-mutex loading (loaded? (project-in folder))) '() (code-of folder)))
    (define (unattended? session) (session-setting session 'unattended))
    (define (say-once! session text)
      (define entry (cons (session-id session) text))
      (when (with-mutex mutex (and (not (member entry said)) (begin (set! said (cons entry said)) #t)))
        (show-notice! session text 'warning)))
    (define (ask-first! session)
      (for-each
        (lambda (folder)
          (case (decided folder)
            [(no) (void)]
            [(yes)
             (let* ([code (code-to-run folder)] [unknown (unknown-code folder code)])
               (cond
                 [(null? unknown) (void)]
                 [(unattended? session)
                  (say-once! session (format "This code of ~a is left out, as nobody is there to say whether it may run:~a" folder (listed unknown)))]
                 [else (ask-about! session folder code (code-question folder unknown))]))]
            [else
             (if (unattended? session)
                 (say-once! session (format "What ~a brings is left out, as nobody is there to say whether it is trusted." folder))
                 (let ([code (code-of folder)]) (ask-about! session folder code (trust-question folder code))))]))
        (projects-of (session-folder session) home))
      #f)
    ;; A call can have been asked for before the code was changed, and that can
    ;; hold rules about it.
    (define (judge call judged)
      (define session (call-session call))
      (define waiting
        (if (unattended? session) '() (apply append (map (lambda (f) (unknown-code f (code-to-run f))) (trusted (session-folder session))))))
      (and (pair? waiting)
           (deny (format "Nothing may run before the user has looked at this code:~a" (listed waiting)))))

    (define (trust-method params)
      (define given (json-ref params "folder"))
      (define value (assoc "trusted" params))
      (unless (and (string? given) (> (string-length given) 0) (char=? (string-ref given 0) #\/))
        (error #f "folder must be an absolute path"))
      (let ([folder (plain-path given)])
        (when value
          (case (cdr value)
            [(#t) (allow! folder (code-of folder))]
            [(#f) (refuse! folder)]
            [else (forget! folder)])
          (settle! #f))
        (list (cons "trusted" (case (decided folder) [(yes) #t] [(no) #f] [else 'null])))))

    (register-source! "projects" (lambda (folder) (apply append (map what-it-brings (trusted folder)))))
    (register-listener! 'session-created "trust" (lambda (session body) (ask-first! session)))
    ;; The question must be there before a model is asked, whether that is for
    ;; a message or to go on with what was left.
    (register-hook! 'message "trust" (lambda (session content origin) (ask-first! session)))
    (register-hook! 'context "trust" (lambda (session sections) (ask-first! session)))
    (register-hook! 'request "trust" ask-first!)
    (register-hook! 'call "trust" judge)
    (register-hook! 'answer "trust" hear-answer)
    (register-method! "trust" trust-method)
    (set! in-trusted trusted)
    trusted))
