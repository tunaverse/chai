(library (support)
  (export new-folder remove-folder call-with-test-engine call-with-engine wait-for-folder work-folder-of
    scripted-plugins say wait records types bodies last-body record-of said-id get
    contains? eventually call-refused results outcomes count-of
    view define-gate tool hook listener sections-of question-of tiny-png)
  (import (chezscheme) (json) (ai) (chai engine) (only (chai plugin) make-agent-tool) (chai engine json) (chai engine system) (chai compaction) (scripted)
    (only (chai engine core) engine-store state-of view-of) (only (chai engine store) storage)
    (only (chai engine storage) stored-records) (only (chai engine tree) record->json))

  (define (new-folder)
    (ensure-folder! "build/scratch")
    (let ([folder (path-join (current-directory) "build/scratch" (random-id))])
      (ensure-folder! (path-join folder "work"))
      folder))
  (define (remove-folder folder) (remove-tree! folder))
  (define (work-folder-of folder) (path-join folder "work"))

  (define (scripted-plugins script . more)
    (lambda ()
      (add-compaction!)
      (register-provider! "scripted" (script-provider script))
      (set-default-settings! '((provider . "scripted") (model . "m1")))
      (for-each (lambda (add) (add)) more)))

  (define (call-with-engine folder plugins procedure)
    (let ([engine (open-engine (path-join folder "data") plugins)])
      (dynamic-wind
        void
        (lambda () (procedure engine))
        (lambda () (close-engine engine 0)))))

  ;; For a test that closed an engine whose tools were at work: they can end
  ;; after it, and until then nobody else gets the folder.
  (define (wait-for-folder folder)
    (eventually "the folder is free"
      (lambda () (let ([lock (lock-file! (path-join folder "data/lock"))]) (and lock (begin (close-port lock) #t))))))

  ;; PROCEDURE is given the engine and a new session in a folder of its own.
  (define (call-with-test-engine plugins procedure)
    (let ([folder (new-folder)])
      (dynamic-wind
        void
        (lambda ()
          (call-with-engine folder plugins
            (lambda (engine) (procedure engine (create-session! engine (work-folder-of folder) '() "s")))))
        (lambda () (remove-folder folder)))))

  (define patience 20000)

  (define (wait engine session)
    (let ([how (wait-until-idle engine session patience)])
      (when (eq? how 'working)
        (error 'wait "the session does not come to rest" (session-state engine session)))
      how))

  (define (say engine session . messages)
    (for-each (lambda (message) (send! engine session message) (wait engine session)) messages))

  (define (records engine session)
    (map record->json (stored-records (storage (engine-store engine)) session 0 1000000)))
  (define (get value . path) (apply json-ref value path))
  (define (types engine session) (map (lambda (r) (get r "type")) (records engine session)))
  (define (bodies engine session type)
    (map (lambda (r) (get r "body"))
         (filter (lambda (r) (equal? (get r "type") type)) (records engine session))))
  (define (last-body engine session type) (car (reverse (bodies engine session type))))
  (define (count-of type engine session) (length (bodies engine session type)))

  ;; The nth record of a type, or the last.
  (define record-of
    (case-lambda
      [(engine session type) (car (reverse (all-of engine session type)))]
      [(engine session type n) (list-ref (all-of engine session type) n)]))
  (define (all-of engine session type)
    (filter (lambda (r) (equal? (get r "type") type)) (records engine session)))

  (define (part-text parts) (get (vector-ref parts 0) "text"))

  (define (said-id engine session text)
    (get (find (lambda (r) (equal? (part-text (get r "body" "parts")) text))
           (reverse (all-of engine session "user-message")))
      "id"))

  ;; Each (NAME OUTCOME TEXT), in the order in which they were saved.
  (define (results engine session)
    (map (lambda (b) (list (get b "name") (get b "outcome") (part-text (get b "parts"))))
         (bodies engine session "tool-result")))

  (define (contains? text part)
    (let ([n (string-length text)] [m (string-length part)])
      (let loop ([i 0])
        (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

  (define (eventually what holds?)
    (let ([end (+ (monotonic-milliseconds) patience)])
      (let loop ()
        (cond
          [(holds?) #t]
          [(> (monotonic-milliseconds) end) (error 'eventually "it never came true" what)]
          [else (pause! 3) (loop)]))))

  ;; The kind of the refusal, or what the thunk gave.
  (define (call-refused thunk)
    (guard (c [(session-error? c) (session-error-kind c)]) (thunk)))
  (define (outcomes engine session) (map cadr (results engine session)))

  ;; The session as a plugin has it.
  (define (view engine session) (view-of engine session (state-of engine session)))

  ;; A gate that a test opens, and that a tool waits at.
  (define-syntax define-gate
    (syntax-rules ()
      [(_ open! wait-at)
       (begin
         (define gate (box #f))
         (define (open!) (set-box! gate #t))
         (define (wait-at) (unless (unbox gate) (pause! 2) (wait-at))))]))

  ;; What adds a tool or a hook, for scripted-plugins.
  (define (tool name start . more)
    (lambda ()
      (register-tool! (apply make-agent-tool name "" '(("type" . "object")) start more))))
  (define (hook point name procedure . seconds)
    (lambda () (apply register-hook! point name procedure seconds)))
  (define (listener event name procedure) (lambda () (register-listener! event name procedure)))

  ;; The texts of a context's prompt.
  (define (sections-of context) (map (lambda (s) (get s "text")) (vector->list (get context "sections"))))
  ;; The only question of a request.
  (define (question-of request) (get (vector-ref (get request "questions") 0) "text"))

  (define (tiny-png width)
    (let ([bytes (make-bytevector 24 0)])
      (bytevector-copy! #vu8(#x89 #x50 #x4E #x47 13 10 26 10) 0 bytes 0 8)
      (bytevector-u32-set! bytes 16 width 'big)
      (bytevector-u32-set! bytes 20 1 'big)
      bytes)))
