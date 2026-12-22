;;; What a project brings for its own sessions, in .chai and .agents/skills: it
;;; is used once the user trusts the folder.
(library (chai projects)
  (export add-projects!)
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

  ;;; ---------------------------------------------------------------- trust

  (define data "trusted folders")

  ;; What the user said of FOLDER: yes, no, or #f for nothing. A yes is also
  ;; for what is below. A no is not, or one to a folder such as /tmp would
  ;; leave out all projects in it without a word.
  (define (decided folder)
    (define said (or (shared-data data) '()))
    (define nearest (find (lambda (f) (assoc f said)) (reverse (folders-to folder))))
    (cond
      [(not nearest) #f]
      [(eq? (cdr (assoc nearest said)) #t) 'yes]
      [(string=? nearest folder) 'no]
      [else #f]))

  (define mutex (make-mutex))
  ;; VALUE is a boolean, or null to be asked again.
  (define (decide! folder value)
    (with-mutex mutex
      (let ([others (remp (lambda (e) (string=? (car e) folder)) (or (shared-data data) '()))])
        (save-shared-data! data (if (boolean? value) (cons (cons folder value) others) others)))))

  (define (question folder)
    (ask
      (format "Do you trust ~a? Its agents, rules, skills and plugins would then be used for sessions there and in all folders below it. A plugin can do whatever you can." folder)
      (list (cons "resources" (vector folder)))))

  ;; The questions that wait, for as long as this process lasts, each (SESSION
  ;; ID . FOLDER): one answer is for them all.
  (define asked '())

  ;; One question for each project, as a folder that holds others can be one
  ;; that its user does not mean.
  (define (ask-first! session home)
    (define (ask-about! folder)
      (let ([id (ask! session (question folder)
                  (list (cons 'kind 'trust) (cons 'holds #t) (cons 'request (string-append "trust " folder))))])
        (with-mutex mutex (set! asked (cons (cons* session id folder) asked)))))
    (unless (session-setting session 'unattended)
      (for-each ask-about! (remp decided (projects-of (session-folder session) home)))))

  (define (hear-answer session request answer)
    (when (equal? (json-ref request "kind") "trust")
      (let ([folder (vector-ref (json-ref request "resources") 0)] [id (json-ref request "id")]
            [value (string->symbol (json-ref answer "value"))])
        (unless (decided folder) (decide! folder (eq? value 'allow)))
        (let-values ([(settled others)
                      (with-mutex mutex
                        (let-values ([(settled others) (partition (lambda (q) (decided (cddr q))) asked)])
                          (set! asked others)
                          (values settled others)))])
          (for-each
            (lambda (q)
              (unless (string=? (cadr q) id)
                ;; One can have gone with its session, or have its answer.
                (guard (c [#t (void)])
                  (answer-approval! (car q) (cadr q) (if (eq? (decided (cddr q)) 'yes) 'allow 'deny)))))
            settled))))
    #f)

  ;;; ---------------------------------------------------------------- what it brings

  (define-record-type project (nongenerative) (sealed #t)
    (fields agents (mutable stamp) (mutable init)))   ; init: registrations, or what the loading raised

  (define (load-init folder)
    (guard (c [(condition? c) c] [#t (make-message-condition (condition-text c))])
      (registrations (init-in folder) folder
        (lambda ()
          (parameterize ([source-directories (list (settings-in folder))]) (load-plugin (init-in folder)))))))

  ;; Its init.ss is run once, or again after a change when it failed.
  (define (registrations-of projects)
    (define loading (make-mutex))
    (lambda (folder)
      (let ([project
             (with-mutex loading
               (let ([p (or (hashtable-ref projects folder #f)
                            (make-project (agents-in (agents-folder folder) (settings-in folder) folder) #f #f))]
                     [stamp (file-stamp (init-in folder))])
                 (when (and stamp (not (equal? stamp (project-stamp p))) (or (not (project-init p)) (condition? (project-init p))))
                   (project-init-set! p (load-init folder))
                   (project-stamp-set! p stamp))
                 (hashtable-set! projects folder p)
                 p))])
        (when (condition? (project-init project))
          (error #f (format "~a did not load: ~a" (init-in folder) (condition-text (project-init project)))))
        (append (list ((project-agents project))) (if (project-init project) (list (project-init project)) '())))))

  (define (trust-method params)
    (define folder (json-ref params "folder"))
    (define value (assoc "trusted" params))
    (unless (and (string? folder) (> (string-length folder) 0) (char=? (string-ref folder 0) #\/))
      (error #f "folder must be an absolute path"))
    (when value (decide! (plain-path folder) (cdr value)))
    (case (decided (plain-path folder))
      [(yes) '(("trusted" . #t))]
      [(no) '(("trusted" . #f))]
      [else '(("trusted" . null))]))

  ;; Gives what gives the trusted projects that a folder is in, the nearest
  ;; first.
  (define (add-projects! home)
    (define what-it-brings (registrations-of (make-hashtable string-hash string=?)))
    (define (trusted folder)
      (filter (lambda (f) (eq? (decided f) 'yes)) (projects-of folder home)))
    (register-source! "projects" (lambda (folder) (apply append (map what-it-brings (trusted folder)))))
    (register-listener! 'session-created "trust" (lambda (session body) (ask-first! session home)))
    ;; The question must be there before the message can be taken up.
    (register-hook! 'message "trust" (lambda (session content origin) (ask-first! session home) #f))
    (register-hook! 'answer "trust" hear-answer)
    (register-method! "trust" trust-method)
    trusted))
