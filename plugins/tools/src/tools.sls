#!chai
(plugin tools)
(import (chai) (sessions) (sessions conditions) (options) (tables) (hooks) (timers) (prefix (sessions state) state:))
(import (only (process) environment-variables))

(tables:define-table all "Maps the name of each tool there is to the tool, made with add!.")

(options:define-option allowed #f (lambda (v) (or (not v) (and (list? v) (for-all string? v))))
  "The names of the tools a session has, or #f for all there are.")

(define-record-type (%tool %make-tool %tool?) (nongenerative) (sealed #t)
  (fields description parameters run resume stop))

(define %types
  `(("string" . ,string?) ("number" . ,real?) ("integer" . ,(lambda (v) (and (integer? v) (exact? v))))
    ("boolean" . ,boolean?) ("array" . ,vector?) ("object" . ,list?)))

(define (%type-name type) (if (string? type) type (and (list? type) (state:ref type "type"))))

(define (%parameter? p)
  (and (list? p) (memv (length p) '(3 4)) (string? (car p)) (assoc (%type-name (cadr p)) %types) (string? (caddr p))
       (or (null? (cdddr p)) (eq? (cadddr p) 'optional))))

;; RUN gets the call, on a thread of its own, and returns a text or an outcome. RESUME, when there is one, is called in
;; its place for a call that had begun when Chai ended; without one the model is told that it may have run. STOP, when
;; there is one, ends what goes on outside Chai.
(define add!
  (case-lambda
    [(name description parameters run) (add! name description parameters run #f #f)]
    [(name description parameters run resume stop)
     "Adds the tool NAME. Each of PARAMETERS is (NAME TYPE DESCRIPTION), with optional at the end for one that may be
left out. TYPE is the name of a JSON type, or a JSON schema that has one."
     (unless (and (string? name) (string? description))
       (assertion-violation 'tools:add! "not a name and a description" name))
     (unless (and (list? parameters) (for-all %parameter? parameters))
       (assertion-violation 'tools:add! "not a list of parameters" parameters))
     (unless (and (procedure? run) (for-all (lambda (p) (or (not p) (procedure? p))) (list resume stop)))
       (assertion-violation 'tools:add! "not procedures" run resume stop))
     (tables:set! all name (%make-tool description parameters run resume stop))]))

(define-record-type (outcome %make-outcome outcome?) (nongenerative) (sealed #t) (fields kind text images data))
(define make-outcome
  (case-lambda
    [(kind text) (make-outcome kind text '() #f)]
    [(kind text images) (make-outcome kind text images #f)]
    [(kind text images data)
     "An outcome of a call. IMAGES, shown to the model after TEXT, are alists with type, a media type, and data, their
bytes. DATA is what the tool gives beside TEXT for programs to read, any JSON value, or #f; the model is not shown it."
     (unless (and (member kind '("done" "failed" "refused" "unknown" "not run" "stopped")) (string? text) (list? images))
       (assertion-violation 'tools:make-outcome "not the kind, the text and the images of an outcome" kind text images))
     (%make-outcome kind text images data)]))
(define (done text) (make-outcome "done" text))
(define (failed text) (make-outcome "failed" text))
(define (refused text) (make-outcome "refused" text))

;; doing: whose code the call is in, and since: from when.
(define-record-type (call %make-call call?) (nongenerative) (sealed #t)
  (fields session id name arguments (mutable started?) (mutable background?) (mutable task) (mutable doing)
    (mutable since)
    (mutable told?) (mutable asked)))

(define argument
  (case-lambda
    [(call name) (argument call name #f)]
    [(call name default)
     (let ([a (assoc name (call-arguments call))]) (if (and a (not (eq? (cdr a) 'null))) (cdr a) default))]))

(define (offered)
  "The tools of the session whose scope is current, as a request to a model has them."
  (list->vector
    (map (lambda (e)
           `(("name" . ,(car e)) ("description" . ,(%tool-description (cdr e)))
             ("parameters" . ,(%schema (%tool-parameters (cdr e))))))
         (filter (lambda (e) (%allowed? (car e))) (tables:entries all)))))
(define (%allowed? name) (or (not (allowed)) (and (member name (allowed)) #t)))

(define (%schema parameters)
  `(("type" . "object")
    ("properties" . ,(map (lambda (p)
                             `(,(car p) . (,@(if (string? (cadr p)) `(("type" . ,(cadr p))) (cadr p))
                                           ("description" . ,(caddr p)))))
                        parameters))
    ("required" . ,(list->vector (map car (remp (lambda (p) (pair? (cdddr p))) parameters))))))

;; What is wrong with the arguments, in words for the model, or #f.
(define (%misfit tool call)
  (exists
    (lambda (p)
      (let ([value (argument call (car p) %absent)])
        (cond
          [(eq? value %absent) (and (null? (cdddr p)) (format "The argument ~a is missing." (car p)))]
          [((cdr (assoc (%type-name (cadr p)) %types)) value) #f]
          [else (format "The argument ~a has to be of the type ~a." (car p) (%type-name (cadr p)))])))
    (%tool-parameters tool)))
(define %absent (list 'absent))

(define (run call)
  "Runs a call and returns its outcome. Every call of every session goes through it, so advice on it can refuse one,
change it or its outcome, or wait."
  (%run-tool call))

(define (%run-tool call)
  (let ([tool (tables:ref all (call-name call))])
    (define (in-tool run)
      (let ([o (%as (tables:owner all (call-name call)) call (lambda () (run call)))]) (if (string? o) (done o) o)))
    (cond
      [(not (and tool (or (call-started? call) (%allowed? (call-name call)))))
       (failed (format "There is no tool ~a." (call-name call)))]
      [(not (call-started? call))
       (cond
         [(%misfit tool call) => failed]
         [else
          (sessions:save-start! (call-session call) (call-id call))
          (call-started?-set! call #t)
          (in-tool (%tool-run tool))])]
      [(%tool-resume tool) => in-tool]
      [else
       (make-outcome "unknown"
         "Chai ended while this ran. It may have run, or run in part: check before running it again.")])))

(define (%as owner call thunk)
  (let ([outer (call-doing call)])
    (define (now-in! owner)
      (call-doing-set! call owner)
      (call-since-set! call (current-time 'time-monotonic))
      (call-told?-set! call #f)
      (%note! call))
    (now-in! owner)
    (let ([o (call-as-owner owner thunk)]) (now-in! outer) o)))

(define (%own-code? call) (equal? (call-doing call) (tables:owner all (call-name call))))

;; A plugin can end Chai, or hold up every thread for ever, and then nothing in it is left to say which one it was. So
;; while a call is in advice, a file says whose.
(define %notes (string-append sessions:folder "/in-advice"))
(define (%in-advice? call) (not (or (equal? (call-doing call) '(tools)) (%own-code? call))))
(define (%note-path call) (format "~a/~a ~a" %notes (sessions:id (call-session call)) (call-id call)))
;; A note that cannot be written, as on a full disk, is one note less: what the call did is told all the same.
(define (%note! call)
  (let ([path (%note-path call)])
    (if (%in-advice? call)
        (guard (c [(i/o-error? c) (void)])
          (call-with-output-file path (lambda (out) (write (call-doing call) out)) 'truncate))
        (delete-file path))))
;; (session . call) of those that were in advice when Chai ended, twice in a row: once can be any kill at a bad moment.
(define %noted '())
(define (%again path) (string-append path ".again"))
(define (%read-notes!)
  (define (split name)
    (let find ([i 0])
      (if (char=? (string-ref name i) #\space)
          (cons (substring name 0 i) (substring name (+ i 1) (string-length name)))
          (find (+ i 1)))))
  (if (file-directory? %notes)
      (for-each
        (lambda (name)
          (let* ([path (string-append %notes "/" name)] [plugin (call-with-input-file path get-line)])
            (cond
              ;; Chai ended between making the note and writing it.
              [(eof-object? plugin) (delete-file path)]
              [else
               (report-warning 'tools "when Chai ended, the plugin ~a was at work on the call ~a" plugin name)
               (cond
                 [(file-exists? (%again path))
                  (set! %noted (cons (split name) %noted))
                  (delete-file path)
                  (delete-file (%again path))]
                 [else (rename-file path (%again path))])])))
        (remp (lambda (name) (string=? (path-extension name) "again")) (directory-list %notes)))
      (mkdir %notes #o700)))

;; Advice runs as whoever calls the procedure, so calling it as it is would blame this plugin for what advice does. Here
;; each piece is called as its owner.
(define (%run-advised call)
  (let ([changes (definition-changes run)])
    (if (exists (lambda (c) (eq? (cadr c) 'override)) changes)
        (run call)
        ((fold-right (lambda (c next) (lambda (call) (%as (car c) call (lambda () ((caddr c) next call)))))
           %run-tool (filter (lambda (c) (eq? (cadr c) 'advice)) changes))
         call))))

(define (%work! call restore)
  (define outcome
    (guard (c [(cancelled? c)
               (when (call-started? call)
                 (let ([tool (tables:ref all (call-name call))])
                   (when (and tool (%tool-stop tool)) ((%tool-stop tool) call))))
               (make-outcome "stopped"
                 (if (call-started? call)
                     "The user stopped this. It may have run in part."
                     "The user stopped this before it ran."))]
              [(%own-code? call) (failed (condition-text c))]
              [else
               (call-as-owner (call-doing call) (lambda () (report c)))
               (failed (format "The plugin ~a failed~a: ~a" (call-doing call)
                         (if (call-started? call) " after this had run" ", so this did not run") (condition-text c)))])
      (let ([o (restore (lambda () (%run-advised call)))])
        (unless (outcome? o) (errorf 'tools:run "not an outcome: ~s" o))
        o)))
  (sessions:save-outcome! (call-session call) (call-id call) (outcome-kind outcome) (outcome-text outcome)
    (outcome-images outcome) (outcome-data outcome)))

(options:define-option most-output (* 200 1024 1024) (lambda (v) (and (fixnum? v) (> v 0)))
  "How many bytes a program that a tool starts may write as its output, past which it is ended.")

(define (environment)
  "The environment that the commands of tools get, ((NAME . VALUE) ...). Plugins advise it to keep something from them."
  (environment-variables))

(hooks:define-hook asking
  "Called with a session, a text and the number of the question's record when a call of the session asks the user that,
on the call's thread.")

(define ask!
  (case-lambda
    [(call text) (ask! call text '())]
    [(call text choices)
     "Asks the user TEXT and returns his answer, a text, for which the call waits as long as it takes. CHOICES are
answers he may pick from; he may write his own all the same. It is an answer to this call alone. A call that begins
again after a restart has to ask the same things in the same order."
     (unless (and (list? choices) (for-all string? choices))
       (assertion-violation 'tools:ask! "not a list of texts" choices))
     (let* ([s (call-session call)] [place (call-asked call)])
       (call-asked-set! call (+ place 1))
       ;; It is the user now who holds the call up, and no plugin.
       (%as '(tools) call
         (lambda ()
           (sessions:ask! s (call-id call) (format "~a asks ~a: ~a" (call-id call) place text) text choices
             (lambda (n) (asking s text n))))))]))

(define (output session call from)
  "What the call CALL of the session with the id SESSION has written so far, from the byte FROM on, as far as one piece
goes: an alist with text, from, to, where the next piece begins, and done, whether there will be no more. #f when the
call writes nothing that is kept. Whatever runs commands advises it."
  #f)

(define %going (make-hashtable equal-hash equal?))
(define (%key s id) (cons (sessions:id s) id))

(define (start! s call)
  "Begins the call CALL of the session S, or goes on with one that had begun when Chai ended. Does nothing when it goes
on already."
  (let ([key (%key s (state:call-id call))] [started? (state:call-started? call)])
    (cond
      [(hashtable-ref %going key #f) (void)]
      ;; Tried again, it could end Chai again, and every session with it.
      [(and (member key %noted) (not started?))
       (sessions:save-outcome! s (state:call-id call) "not run"
         "Chai ended while a plugin was at work on this, before it ran." '() #f)]
      [else
       (let ([call (%make-call s (state:call-id call) (state:call-name call) (state:call-arguments call) started?
                     (state:call-ended? call) #f '(tools) (current-time 'time-monotonic) #f 0)])
        (hashtable-set! %going key call)
        (call-with-cancellation-masked
          (lambda (_) (call-task-set! call (fork-task (lambda (restore) (%work! call restore))))))
        (spawn-task
          (lambda (restore)
            (join-task (call-task call))
            (hashtable-delete! %going key)
            (delete-file (%again (%note-path call)))
            (sessions:touch! s))))])))

;; One that had not begun cannot begin any more, as its start is saved first and cannot follow this.
(define (%save-cut-off! call why)
  (if (call-started? call)
      (sessions:save-outcome! (call-session call) (call-id call) "unknown"
        (format "This was cut off as ~a. It may have run, or run in part." why) '() #f)
      (sessions:save-outcome! (call-session call) (call-id call) "not run"
        (format "This was cut off as ~a, before it ran." why) '() #f)))

(define %seconds-to-stop 3)

(define (stop! s call)
  "Stops a call. It has an outcome a few seconds later at most, whatever its code does."
  (let ([id (state:call-id call)])
    (when (state:call-started? call) (start! s call))
    (let ([going (hashtable-ref %going (%key s id) #f)])
      (cond
        [going
         (cancel-task (call-task going) 'stopped)
         (spawn-task
           (lambda (restore)
             (timers:sleep %seconds-to-stop)
             (when (eq? going (hashtable-ref %going (%key s id) #f))
               (stop-task (call-task going))
               (sessions:acting-for s
                 (lambda ()
                   (report-warning 'tools "~a does not end when it is stopped, and was cut off in ~a" (call-doing going)
                     id)))
               (%save-cut-off! going "it did not stop"))))]
        [else (sessions:save-outcome! s id "not run" "The user stopped this before it ran." '() #f)]))))

(define (%wait-for s calls enough?)
  (sessions:wait-until s
    (lambda ()
      (or (enough?)
          (let ([open (map state:call-id (sessions:open-calls s))])
            ;; One that is open and does not go on could not save its end.
            (not (exists (lambda (c)
                           (and (member (state:call-id c) open) (hashtable-ref %going (%key s (state:call-id c)) #f)))
                   calls)))))))

(define (run-calls! s calls)
  "Runs CALLS of the session S at one time. Returns when all have ended, or when the session is to stop."
  (for-each (lambda (c) (start! s c)) calls)
  (%wait-for s calls (lambda () (sessions:stopping? s))))

(define (stop-calls! s calls)
  "Stops CALLS of the session S, and returns when all have ended."
  (for-each (lambda (c) (stop! s c)) calls)
  (%wait-for s calls (lambda () #f)))

(define (background! call text)
  "Gives the call the result TEXT now, unless it has it already. What the tool returns at its end then comes to the
session as a message."
  (unless (call-background? call)
    (call-background?-set! call #t)
    (sessions:save-outcome! (call-session call) (call-id call) "background" text '() #f)))

;;; Plugins that hold a call up

(options:define-option patience 5 (lambda (v) (and (real? v) (> v 0)))
  "Seconds after which the user is told that advice holds a call up.")
(define (%watch!)
  (define now (current-time 'time-monotonic))
  (vector-for-each
    (lambda (call)
      (let ([held (time-second (time-difference now (call-since call)))])
        (when (and (%in-advice? call) (not (call-told? call)) (>= held (patience)))
          (call-told?-set! call #t)
          (sessions:acting-for (call-session call)
            (lambda ()
              (report-warning 'tools "the plugin ~a has held up the call ~a of ~a for ~a seconds"
                (call-doing call) (call-id call) (sessions:id (call-session call)) held))))))
    (hashtable-values %going)))

(define (%name-chat call)
  (sessions:name! (sessions:id (call-session call)) (format "tools:name:~a" (call-id call)) (argument call "title"))
  (done "The chat has the name."))

(add! "name_chat" "Gives this chat the name by which the user finds it among their chats. When they ask for a name, call \
this once with a few words for what the chat is about; there is nothing to look up first."
  '(("title" "string" "The name"))
  %name-chat %name-chat #f)

(hooks:add! sessions:opened
  (lambda (s)
    (let ([names (sessions:about s "tools")]) (when names (options:set-local! allowed (vector->list names))))
    (for-each (lambda (c) (start! s c)) (sessions:background s))))
(%read-notes!)
(timers:run-after 1 %watch! 1)
