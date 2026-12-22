(library (chai engine patterns)
  (export matches?)
  (import (chezscheme))

  ;; Whether PATTERN, in which * stands for any text, is all of TEXT. It
  ;; looks back only to the last *, so no pattern takes long.
  (define (matches? pattern text)
    (define m (string-length pattern))
    (define n (string-length text))
    (let loop ([p 0] [i 0] [star #f] [from 0])
      (cond
        [(and (fx< p m) (char=? (string-ref pattern p) #\*)) (loop (fx+ p 1) i p i)]
        [(fx= i n) (fx= p m)]
        [(and (fx< p m) (char=? (string-ref pattern p) (string-ref text i)))
         (loop (fx+ p 1) (fx+ i 1) star from)]
        [star (loop (fx+ star 1) (fx+ from 1) star (fx+ from 1))]
        [else #f]))))
