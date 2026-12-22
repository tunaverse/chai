;;; The clients that have tools of their own. An instance is a name that a
;;; client keeps, and a run is one process of it, which may lose its
;;; connection and come back.
(library (chai engine presence)
  (export make-presence connect-client! disconnect-client! connected notify! senders
    expect! forget! returned return!)
  (import (chezscheme))

  (define-record-type presence (nongenerative) (sealed #t)
    (fields mutex
            connections   ; instance -> (run . send)
            results)      ; (session . call) -> #f, or the outcome that came
    (protocol
      (lambda (new)
        (lambda ()
          (new (make-mutex) (make-hashtable string-hash string=?)
            (make-hashtable equal-hash equal?))))))

  (define-syntax with-presence
    (syntax-rules () [(_ p body ...) (with-mutex (presence-mutex p) body ...)]))

  ;; SEND takes a method and its parameters. #f when another run of this
  ;; instance is connected.
  (define (connect-client! p instance run send)
    (with-presence p
      (let ([now (hashtable-ref (presence-connections p) instance #f)])
        (and (or (not now) (string=? (car now) run))
             (begin (hashtable-set! (presence-connections p) instance (cons run send)) #t)))))

  ;; Unless the same run has a newer connection.
  (define (disconnect-client! p instance send)
    (with-presence p
      (let ([now (hashtable-ref (presence-connections p) instance #f)])
        (when (and now (eq? (cdr now) send))
          (hashtable-delete! (presence-connections p) instance)))))

  (define (connected p instance)
    (with-presence p (hashtable-ref (presence-connections p) instance #f)))
  (define (notify! connection method params) ((cdr connection) method params))
  (define (senders p)
    (with-presence p (vector->list (hashtable-values (presence-connections p)))))

  (define (expect! p session call)
    (with-presence p (hashtable-set! (presence-results p) (cons session call) #f)))
  (define (forget! p session call)
    (with-presence p (hashtable-delete! (presence-results p) (cons session call))))
  (define (returned p session call)
    (with-presence p (hashtable-ref (presence-results p) (cons session call) #f)))
  ;; #f when nobody waits for it. The first that comes is the one.
  (define (return! p session call outcome)
    (with-presence p
      (let ([key (cons session call)] [results (presence-results p)])
        (and (hashtable-contains? results key)
             (begin
               (unless (hashtable-ref results key #f) (hashtable-set! results key outcome))
               #t))))))
