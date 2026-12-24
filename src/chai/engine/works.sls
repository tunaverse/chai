;;; Work that goes on after its call has its result: reading it, waiting for
;;; it and stopping it.
(library (chai engine works)
  (export go-on-with-works! end-works! works-left? read-work send-call-to-background!
    start-work! wait-for-work stop-work! session-works work-output)
  (import (chezscheme) (chai engine json) (chai engine errors) (chai engine system) (chai engine live)
    (chai engine state) (chai engine store) (chai engine tree) (chai engine registry) (chai engine core)
    (chai engine sessions) (chai engine calls)
    (only (chai engine settings) json-value))

  (define (works-left? engine session) (pair? (state-works (state-of engine session))))

  ;; All of it needs its tools, so nothing is gone on with while these could
  ;; not be loaded.
  (define (go-on-with-works! engine session)
    (unless (engine-problem engine)
      (for-each
        (lambda (w)
          (guard (c [#t (report session c)])
            (unless (or (find-under-way engine session (work-call w)) (go-on-with-work! engine session w))
              (tell-of-left-work! engine session w))))
        (state-works (state-of engine session)))))

  ;; Once, though Chai is started again before the plugin is put right.
  (define (tell-of-left-work! engine session w)
    (engine-save! engine session #f
      (draft "notice"
        (object (field "level" "warning") (field "work" (work-name w))
          (field "text"
            (format "~a is left as it is: there is no tool named ~a while a plugin has not loaded. Chai goes on with it once that loads."
              (work-name w) (work-tool w))))
        (string-append "left " (work-call w)))))

  (define (no-work name) (refuse 'out-of-date "no such work goes on" name))

  ;; NAME is #f for all.
  (define (end-works! engine session name)
    (define works (state-works (state-of engine session)))
    (define wanted (if name (filter (lambda (w) (string=? (work-name w) name)) works) works))
    (when (and name (null? wanted)) (no-work name))
    (when (and (pair? wanted) (engine-problem engine))
      (refuse 'working (string-append "its work cannot be ended: " (engine-problem engine)) session))
    (let ([left (remp (lambda (w) (tell-work-to-end! engine session w)) wanted)])
      (when (pair? left)
        (refuse 'working
          (format "~{~a~^, ~} cannot be ended, as the tool for that is not there while a plugin has not loaded" (map work-name left)) session))))

  ;; Gives the name of the work.
  (define (send-call-to-background! engine session call)
    (define under-way (find-under-way engine session call))
    (or (and under-way ((under-way-to-background! under-way) "The user sent this to the background." (lambda (name) '())))
        (refuse 'out-of-date "this call has not begun, has ended, or cannot go on in the background" call)))

  (define (text-of parts)
    (apply string-append (map (lambda (part) (or (json-ref part "text") "")) (items parts))))

  ;; Three values: what there is to read of it from place AT on, or from the
  ;; earliest that is still held; the place where that begins; and whether it
  ;; goes on. Of a session that is the last it said, and of work that has
  ;; ended what came of it, whole.
  (define (read-work engine session name at)
    (define state (state-of engine session))
    (define live (engine-live engine))
    (cond
      [(find-work state name)
       => (lambda (w)
            (cond
              [(find (lambda (p) (string=? (piece-key p) (work-call w))) (live-pieces live session))
               => (lambda (p) (let-values ([(text from) (piece-from live p at)]) (values text from #t)))]
              [(work-session engine session w) => (lambda (child) (values (or (last-words (state-of engine child)) "") 0 #t))]
              [else (values "" 0 #t)]))]
      [(find (lambda (n) (and (string=? (news-work n) name) (eq? (news-about n) 'ended))) (state-news state))
       => (lambda (n)
            (values (text-of (json-ref (record-body (engine-store engine) session (news-id n)) "parts")) 0 #f))]
      [else (no-work name)]))

  (define (check-session who session)
    (unless (session? session) (assertion-violationf who "~s is not a session" session)))
  (define (check-name who name)
    (unless (or (not name) (string? name)) (assertion-violationf who "~s is not the name of any work" name)))

  (define start-options '(origin end request))
  (define ends '(starts-turn joins-next shown))

  ;; Has a TOOL work for SESSION though no model called it, and gives the name
  ;; of the work. ARGUMENTS is an alist. OPTIONS: origin, which can also be user,
  ;; for what he asked for himself, and is judged by no rule; end, whether the
  ;; end of it starts a turn, is told with the next request, or is only shown to
  ;; the user, as when it is left out; and request, with which it is begun only
  ;; once.
  (define start-work!
    (case-lambda
      [(session tool arguments) (start-work! session tool arguments '())]
      [(session tool arguments options)
       (define who 'start-work!)
       (define (option name) (cond [(assq name options) => cdr] [else #f]))
       (define given (json-value arguments))
       (define end (or (option 'end) 'shown))
       (check-session who session)
       (unless (string? tool) (assertion-violationf who "~s is not the name of a tool" tool))
       (unless (or (null? given) (pair? given)) (assertion-violationf who "~s is not a list of arguments with their values" arguments))
       (unless (and (list? options) (for-all (lambda (o) (and (pair? o) (memq (car o) start-options))) options))
         (assertion-violationf who "~s is not a list of some of ~s with their values" options start-options))
       (unless (memq end ends) (assertion-violationf who "~s is not one of ~s" end ends))
       (unless (or (not (option 'request)) (string? (option 'request)))
         (assertion-violationf who "~s is not a request's id" (option 'request)))
       (begin-new-work! (session-engine session) (session-id session) tool given
         (origin-from who (option 'origin) '(user session schedule)) (symbol->string end) (option 'request))]))

  ;; What goes on in it, oldest first, each with work, its name; tool; call;
  ;; session, when that does it; and origin and end when no call began it.
  (define (session-works session)
    (check-session 'session-works session)
    (map work->json (state-works (state-of (session-engine session) (session-id session)))))

  (define work-output
    (case-lambda
      [(session name) (work-output session name 0)]
      [(session name at)
       (check-session 'work-output session)
       (check-name 'work-output name)
       (read-work (session-engine session) (session-id session) name at)]))

  (define stop-work!
    (case-lambda
      [(session) (stop-work! session #f)]
      [(session name)
       (check-session 'stop-work! session)
       (check-name 'stop-work! name)
       (when (session-present? session) (end-works! (session-engine session) (session-id session) name))]))

  ;; Has CALL wait for the work NAME, or for the first that calls began to end
  ;; when it is #f,
  ;; for MS milliseconds at most, or as long as it takes when they are #f.
  ;; Gives why it need not wait any more, and the work: ended; asks, when work
  ;; waits for an answer of this agent; message, when the user has said
  ;; something; time; or none, when nothing goes on.
  (define wait-for-work
    (case-lambda
      [(call name) (wait-for-work call name #f)]
      [(call name ms)
       (check-name 'wait-for-work name)
       (let* ([session (call-session call)] [engine (session-engine session)] [id (session-id session)]
              [store (engine-store engine)] [until (and ms (+ (monotonic-milliseconds) ms))])
         (define (now) (state-of engine id))
         (define awaited
           (map work-name
             (filter (lambda (w) (if name (string=? (work-name w) name) (not (work-begun w)))) (state-works (now)))))
         (let loop ()
           (let* ([version (version-of engine id)] [s (now)] [left (and until (- until (monotonic-milliseconds)))])
             (cond
               [(null? awaited) (values 'none #f)]
               [(find (lambda (w) (not (find-work s w))) awaited) => (lambda (w) (values 'ended w))]
               [(find (lambda (n) (not (eq? (news-about n) 'ended))) (untold s))
                => (lambda (n) (values 'asks (news-work n)))]
               [(or (state-cancelled? s) (exists steer? (state-pending s))) (values 'message #f)]
               [(and left (<= left 0)) (values 'time #f)]
               [else
                ;; It must see that its engine closes.
                (call-cancelled? call)
                (wait-store! store (lambda () (not (= version (session-version store id)))) (min 1000 (or left 1000)))
                (loop)]))))])))
