(library (chai engine client-tools)
  (export client-tool tell-result-saved! client-patience)
  (import (chezscheme) (chai engine json) (chai engine system) (chai engine presence) (chai engine store) (chai engine registry)
    (chai engine core))

  ;; Milliseconds: for a client that is away when its tool is called, and for
  ;; one that leaves with a call. Nothing has begun in the first case.
  (define client-patience (make-parameter '(3000 . 600000)))

  ;; So that the client may forget it.
  (define (tell-result-saved! engine session call)
    (for-each
      (lambda (connection)
        (notify! connection "tool-saved" (object (field "session" session) (field "call" call))))
      (senders (engine-presence engine))))

  ;; The tool that TOLD, as the model was told of it, says that a client has.
  (define (client-tool engine told)
    (define instance (json-ref told "client"))
    (define rerunnable? (json-ref told "rerunnable"))
    (define presence (engine-presence engine))
    (define store (engine-store engine))
    (define (connection) (connected presence instance))
    (define (wait-for ready? ms) (wait-store! store ready? ms))

    ;; Has the client run the call, and asks again whenever it comes back, as
    ;; it keeps what the call gave. RUN is the process that may have begun it,
    ;; or #f when any may run it.
    (define (exchange call run)
      (define session (session-id (call-session call)))
      (define id (call-id call))
      (define (tell! connection method . more)
        (notify! connection method
          (apply object (field "session" session) (field "call" id) more)))
      (define (ask! connection)
        (tell! connection "tool-call" (field "name" (call-name call))
          (field "arguments" (call-arguments call))))
      (define (loop asked away-since)
        (let ([version (version-of engine session)] [now (connection)])
          (cond
            [(returned presence session id) => values]
            [(call-cancelled? call)
             (when now (tell! now "tool-cancel"))
             (unknown "The user stopped this while a client ran it. It may have done part of its work.")]
            [(and now run (not (string=? (car now) run)))
             (unknown "The client that ran this was started anew meanwhile. Whether it finished is not known.")]
            [(and now (not (eq? now asked))) (ask! now) (loop now #f)]
            [(and away-since (> (- (monotonic-milliseconds) away-since) (cdr (client-patience))))
             (unknown "The client that ran this went away and has not come back.")]
            [else
             (wait-for
               (lambda ()
                 (or (returned presence session id) (not (eq? now (connection)))
                     (not (= version (session-version store session)))))
               1000)
             (loop asked (and (not now) (or away-since (monotonic-milliseconds))))])))
      (dynamic-wind
        (lambda () (expect! presence session id))
        (lambda () (loop #f #f))
        (lambda () (forget! presence session id))))

    (define (start call)
      (wait-for connection (car (client-patience)))
      (let ([now (connection)])
        (cond
          [(not now)
           (not-run (format "The client that has this tool, ~a, is not connected." instance))]
          [rerunnable? (exchange call #f)]
          [else
           (intend! call (object (field "run" (car now))))
           (exchange call (car now))])))

    (make-agent-tool (json-ref told "name") (json-ref told "description")
      (json-ref told "parameters") start
      (lambda (call data) (exchange call (json-ref data "run"))))))
