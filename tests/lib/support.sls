(library (support)
  (export new-folder remove-folder call-with-test-agent call-with-agent work-folder-of
    scripted-plugins say wait records types bodies last-body record-of said-id get
    contains? eventually call-refused results outcomes count-of
    define-gate tool hook tiny-png)
  (import (chezscheme) (json) (ai) (agent) (only (agent plugin) make-agent-tool) (agent json) (agent system) (scripted)
    (only (agent engine) agent-store) (only (agent store) storage)
    (only (agent storage) stored-records) (only (agent tree) record->json))

  (define (new-folder)
    (ensure-folder! "build/scratch")
    (let ([folder (path-join (current-directory) "build/scratch" (random-id))])
      (ensure-folder! (path-join folder "work"))
      folder))
  (define (remove-folder folder) (remove-tree! folder))
  (define (work-folder-of folder) (path-join folder "work"))

  (define (scripted-plugins script . more)
    (lambda ()
      (register-provider! "scripted" (script-provider script))
      (set-default-settings! '((provider . "scripted") (model . "m1")))
      (for-each (lambda (add) (add)) more)))

  (define (call-with-agent folder plugins procedure)
    (let ([agent (open-agent (path-join folder "data") plugins)])
      (dynamic-wind
        void
        (lambda () (procedure agent))
        (lambda () (close-agent agent 0)))))

  ;; PROCEDURE is given the agent and a new session in a folder of its own.
  (define (call-with-test-agent plugins procedure)
    (let ([folder (new-folder)])
      (dynamic-wind
        void
        (lambda ()
          (call-with-agent folder plugins
            (lambda (agent) (procedure agent (create-session! agent (work-folder-of folder) '() "s")))))
        (lambda () (remove-folder folder)))))

  (define patience 20000)

  (define (wait agent session)
    (let ([how (wait-until-idle agent session patience)])
      (when (eq? how 'working)
        (error 'wait "the session does not come to rest" (session-state agent session)))
      how))

  (define (say agent session . messages)
    (for-each (lambda (message) (send! agent session message) (wait agent session)) messages))

  (define (records agent session)
    (map record->json (stored-records (storage (agent-store agent)) session 0 1000000)))
  (define (get value . path) (apply json-ref value path))
  (define (types agent session) (map (lambda (r) (get r "type")) (records agent session)))
  (define (bodies agent session type)
    (map (lambda (r) (get r "body"))
         (filter (lambda (r) (equal? (get r "type") type)) (records agent session))))
  (define (last-body agent session type) (car (reverse (bodies agent session type))))
  (define (count-of type agent session) (length (bodies agent session type)))

  ;; The nth record of a type, or the last.
  (define record-of
    (case-lambda
      [(agent session type) (car (reverse (all-of agent session type)))]
      [(agent session type n) (list-ref (all-of agent session type) n)]))
  (define (all-of agent session type)
    (filter (lambda (r) (equal? (get r "type") type)) (records agent session)))

  (define (part-text parts) (get (vector-ref parts 0) "text"))

  (define (said-id agent session text)
    (get (find (lambda (r) (equal? (part-text (get r "body" "parts")) text))
           (reverse (all-of agent session "user-message")))
      "id"))

  ;; Each (NAME OUTCOME TEXT), in the order in which they were saved.
  (define (results agent session)
    (map (lambda (b) (list (get b "name") (get b "outcome") (part-text (get b "parts"))))
         (bodies agent session "tool-result")))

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
  (define (outcomes agent session) (map cadr (results agent session)))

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
  (define (hook point name procedure) (lambda () (register-hook! point name procedure)))

  (define (tiny-png width)
    (let ([bytes (make-bytevector 24 0)])
      (bytevector-copy! #vu8(#x89 #x50 #x4E #x47 13 10 26 10) 0 bytes 0 8)
      (bytevector-u32-set! bytes 16 width 'big)
      (bytevector-u32-set! bytes 20 1 'big)
      bytes)))
