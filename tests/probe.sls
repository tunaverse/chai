#!chai
(plugin probe)
(import (chai) (tools))

;; How long a task that is ready waits for the main thread, asked every two
;; milliseconds, and in whose code the main thread was meanwhile.
(define %waits '())
(define %asked #f)
(define %seen '())

(define (%ms)
  (let ([t (current-time 'time-monotonic)]) (+ (* 1000.0 (time-second t)) (/ (time-nanosecond t) 1000000.0))))
(define (%gc-ms)
  (let ([t (sstats-gc-real (statistics))]) (+ (* 1000.0 (time-second t)) (/ (time-nanosecond t) 1000000.0))))

(define (%frames)
  (call/cc
    (lambda (k)
      (let loop ([o (inspect/object k)] [n 0] [names '()])
        (if (or (= n 14) (not (eq? (o 'type) 'continuation)))
            (reverse names)
            (let ([name (guard (c [#t #f]) ((o 'code) 'name))])
              (loop (o 'link) (+ n 1) (if name (cons name names) names))))))))

(define (%probe)
  (sleep (make-time 'time-duration 2000000 0))
  (let ([from (%ms)] [gc (%gc-ms)] [collections (collections)] [waited #f])
    (set! %seen '())
    (set! %asked from)
    (spawn-task (lambda (restore) (set! waited (- (%ms) from)) (set! %asked #f)))
    (let wait () (unless waited (sleep (make-time 'time-duration 200000 0)) (wait)))
    (set! %waits (cons (list waited (- (%gc-ms) gc) %seen) %waits)))
  (%probe))

(define %probing (fork-task (lambda (restore) (%probe))))

(define (%report call)
  (let* ([all (list-sort (lambda (a b) (> (car a) (car b))) %waits)] [n (length all)])
    (define (at share) (car (list-ref all (exact (floor (* share n))))))
    (set! %waits '())
    (format "~a waits: at most ~,1f ms, 1 in 1000 over ~,1f ms, 1 in 100 over ~,1f ms, half over ~,2f ms\n~{~a\n~}"
      n (caar all) (at 1/1000) (at 1/100) (at 1/2)
      (map (lambda (w) (format "  ~,1f ms, of which collecting ~,1f ms ~s" (car w) (cadr w) (caddr w)))
        (list-head all (min n 12))))))

(tools:add! "probe" "Tells how long the main thread was held." '() %report)
(advice-add! tick
  (lambda (next)
    (next)
    (when (and %asked (> (- (%ms) %asked) 3)) (set! %asked #f) (set! %seen (cons (current-owner) (%frames))))))
