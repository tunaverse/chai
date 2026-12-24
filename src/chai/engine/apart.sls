(library (chai engine apart)
  (export start-thread run-apart ending-how ending-value undisturbed)
  (import (chezscheme) (chai engine errors) (chai engine system))

  ;; A forked thread's own exit handler ends the thread without a word, so
  ;; whoever waits for it would wait for ever.
  (define (refuse-to-leave!)
    (define (refuse-leaving . arguments) (error 'exit "a plugin may not end Chai"))
    (exit-handler refuse-leaving)
    (abort-handler refuse-leaving)
    (reset-handler refuse-leaving))

  ;; ENDED is called with what THUNK raised, or #f, once it has ended; and
  ;; here, with why, when there can be no more threads. False then.
  (define (start-thread thunk ended)
    (let ([trouble
           (guard (c [#t c])
             (fork-thread
               (lambda ()
                 (ended
                   (guard (c [#t c])
                     (refuse-to-leave!)
                     (thunk)
                     #f))))
             #f)])
      (when trouble (ended trouble))
      (not trouble)))

  (define whole? (make-thread-parameter #f))

  ;; For a change to what other threads read, which would otherwise be left
  ;; half made when run-apart gives up what makes it.
  (define-syntax undisturbed
    (syntax-rules () [(_ body ...) (parameterize ([whole? #t]) body ...)]))

  (define ticks-between-looks 1000000)
  (define ticks-when-left 1000)

  ;; how: returned, with the value; raised, with the condition; or left, with
  ;; #f, when the time was up or nobody wanted it any more.
  (define-record-type ending (nongenerative) (sealed #t) (fields how value))

  ;; Runs THUNK on a thread of its own, and gives its ending: left after MS, or
  ;; once STOP? says so. A thunk left behind ends the next time it runs Scheme
  ;; code; one in a foreign call, when that returns.
  (define (run-apart ms stop? thunk)
    (define mutex (make-mutex))
    (define ended (make-condition))
    (define result #f)
    (define left? #f)
    (define end (and ms (+ (monotonic-milliseconds) ms)))
    (define (look)
      (when (and left? (not (whole?))) (raise 'left-behind))
      (set-timer (if left? ticks-when-left ticks-between-looks)))
    (define (finish! r)
      (with-mutex mutex (set! result r) (condition-broadcast ended)))
    (fork-thread
      (lambda ()
        (define (run)
          (refuse-to-leave!)
          ;; A thread begins with the parameters of the one that made it.
          (whole? #f)
          (timer-interrupt-handler look)
          (set-timer ticks-between-looks)
          (make-ending 'returned (thunk)))
        (finish!
          ;; The look can come when the thunk has just ended, and what it then
          ;; raises would find no handler. It comes no more once it has raised.
          (guard (c [#t (make-ending 'raised c)])
            (let ([ending (guard (c [#t (make-ending 'raised c)]) (run))])
              (set-timer 0)
              ending)))))
    (let loop ()
      (cond
        [(with-mutex mutex
           (or result
               (begin (condition-wait ended mutex (deadline-after 50)) result)))]
        [(or (and end (> (monotonic-milliseconds) end)) (stop?))
         (with-mutex mutex (or result (begin (set! left? #t) (make-ending 'left #f))))]
        [else (loop)]))))
