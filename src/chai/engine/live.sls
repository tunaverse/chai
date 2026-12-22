(library (chai engine live)
  (export make-live live-append! live-remove! live-pieces piece-key piece-kind piece-name
    piece-asked piece-from)
  (import (chezscheme) (chai engine apart))

  (define-record-type piece (nongenerative) (sealed #t)
    (fields key kind name
            asked   ; the id of the model-started that it answers, or #f
            (mutable text) (mutable size)
            (mutable base)))   ; how much was dropped from its beginning

  (define-record-type live (nongenerative) (sealed #t)
    (fields mutex sessions)
    (protocol
      (lambda (new)
        (lambda () (new (make-mutex) (make-hashtable string-hash string=?))))))

  (define longest-output 65536)

  (define (append-text! p text)
    (let* ([n (string-length text)] [size (piece-size p)] [needed (fx+ size n)])
      (when (fx> needed (string-length (piece-text p)))
        (let ([wider (make-string (fxmax 256 (fx* 2 needed)))])
          (string-copy! (piece-text p) 0 wider 0 size)
          (piece-text-set! p wider)))
      (string-copy! text 0 (piece-text p) size n)
      (piece-size-set! p needed)
      (when (and (eq? (piece-kind p) 'output) (fx> needed (fx* 2 longest-output)))
        (let ([dropped (fx- needed longest-output)])
          (piece-text-set! p (substring (piece-text p) dropped needed))
          (piece-size-set! p longest-output)
          (piece-base-set! p (fx+ (piece-base p) dropped))))))

  (define-syntax with-live
    (syntax-rules () [(_ live body ...) (undisturbed (with-mutex (live-mutex live) body ...))]))

  (define (live-append! live session key kind name asked text)
    (with-live live
      (let* ([pieces (hashtable-ref (live-sessions live) session '())]
             [p (or (find (lambda (p) (string=? (piece-key p) key)) pieces)
                    (let ([p (make-piece key kind name asked "" 0 0)])
                      (hashtable-set! (live-sessions live) session (append pieces (list p)))
                      p))])
        (append-text! p text))))

  (define (live-remove! live session gone?)
    (with-live live
      (let ([left (remp gone? (hashtable-ref (live-sessions live) session '()))])
        (if (null? left)
            (hashtable-delete! (live-sessions live) session)
            (hashtable-set! (live-sessions live) session left)))))

  (define (live-pieces live session)
    (with-live live (hashtable-ref (live-sessions live) session '())))

  ;; The text from place AT on, or from the earliest still held, and the
  ;; place where it begins. A place beyond the end is one of an earlier
  ;; engine's.
  (define (piece-from live p at)
    (with-live live
      (let ([start (if (> at (+ (piece-base p) (piece-size p))) (piece-base p) (max at (piece-base p)))])
        (values (substring (piece-text p) (- start (piece-base p)) (piece-size p)) start)))))
