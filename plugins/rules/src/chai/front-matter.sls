;;; Of YAML, what people write at the head of a Markdown file: names with
;;; plain or quoted values, lists and maps, on one line or over indented ones.
(library (chai front-matter)
  (export split-front-matter named-entries entry-text entry-value file-text trimmed names? names-in)
  (import (chezscheme))

  (define (file-text path)
    (let ([text (call-with-port
                  (open-file-input-port path (file-options) (buffer-mode block)
                    (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace)))
                  get-string-all)])
      (if (eof-object? text) "" text)))

  (define (lines text)
    (define (without-return line)
      (let ([n (string-length line)])
        (if (and (> n 0) (char=? (string-ref line (- n 1)) #\return)) (substring line 0 (- n 1)) line)))
    (call-with-port (open-input-string text)
      (lambda (in)
        (let loop ([found '()])
          (let ([line (get-line in)])
            (if (eof-object? line) (reverse found) (loop (cons (without-return line) found))))))))

  ;; For register-setting!, of one that is a list of names or patterns.
  (define (names? value)
    (or (null? value) (and (vector? value) (for-all (lambda (n) (and (string? n) (not (string=? n "")))) (vector->list value)))))
  ;; One that is empty in Scheme is no vector.
  (define (names-in value) (if (vector? value) (vector->list value) '()))

  (define (trimmed text)
    (let* ([n (string-length text)]
           [start (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref text i))) (loop (+ i 1)) i))]
           [end (let loop ([i n]) (if (and (> i start) (char-whitespace? (string-ref text (- i 1)))) (loop (- i 1)) i))])
      (substring text start end)))

  (define (joined texts between)
    (if (null? texts)
        ""
        (fold-left (lambda (whole text) (string-append whole between text)) (car texts) (cdr texts))))

  ;; Two values: the lines of the head, each (NUMBER . TEXT), and the text
  ;; after it. A file without a head has no lines.
  (define (split-front-matter text)
    (define all (lines text))
    (define (end? line) (string=? (trimmed line) "---"))
    (if (and (pair? all) (end? (car all)))
        (let loop ([rest (cdr all)] [n 2] [head '()])
          (cond
            [(null? rest) (values '() text)]
            [(end? (car rest)) (values (reverse head) (trimmed (joined (cdr rest) "\n")))]
            [else (loop (cdr rest) (+ n 1) (cons (cons n (car rest)) head))]))
        (values '() text)))

  (define (wrong n what . irritants) (error #f (format "line ~a: ~a" n (apply format what irritants))))

  (define (indent line)
    (let loop ([i 0])
      (if (and (< i (string-length line)) (memv (string-ref line i) '(#\space #\tab))) (loop (+ i 1)) i)))
  (define (empty? line)
    (let ([text (trimmed line)]) (or (string=? text "") (char=? (string-ref text 0) #\#))))
  (define (item? line)
    (let ([text (trimmed line)])
      (or (string=? text "-") (and (> (string-length text) 1) (string=? (substring text 0 2) "- ")))))

  ;; first is what stands behind the name on its line, and more the lines that
  ;; belong to it, each (NUMBER . TEXT).
  (define-record-type entry (nongenerative) (sealed #t) (fields n first more))

  ;; (NAME . entry) of each, in their order. WRONG! is called with what is no
  ;; name with a value, which is then left out.
  (define (named-entries numbered wrong!)
    (let ([numbered (memp (lambda (l) (not (empty? (cdr l)))) numbered)])
      (if (not numbered)
          '()
          (let ([own (indent (cdar numbered))])
            (define (mine? l) (or (empty? (cdr l)) (> (indent (cdr l)) own) (and (= (indent (cdr l)) own) (item? (cdr l)))))
            (let loop ([rest numbered] [found '()])
              (cond
                [(null? rest) (reverse found)]
                [(empty? (cdar rest)) (loop (cdr rest) found)]
                [(name-in (cdar rest))
                 => (lambda (named)
                      (let more ([after (cdr rest)] [taken '()])
                        (if (and (pair? after) (mine? (car after)))
                            (more (cdr after) (cons (car after) taken))
                            (loop after
                              (cons (cons (car named) (make-entry (caar rest) (cdr named) (reverse taken))) found)))))]
                [else (wrong! (caar rest) (cdar rest)) (loop (cdr rest) found)]))))))

  ;; (NAME . the rest of the line), or #f.
  (define (name-in line)
    (define text (trimmed line))
    (define n (string-length text))
    (define (named name at)
      (and (< at n) (char=? (string-ref text at) #\:) (or (= (+ at 1) n) (char-whitespace? (string-ref text (+ at 1))))
           (cons name (trimmed (substring text (+ at 1) n)))))
    (cond
      [(memv (string-ref text 0) '(#\" #\'))
       (guard (c [#t #f]) (let-values ([(name at) (quoted 0 text 0)]) (named name at)))]
      [else
       (let loop ([i 0])
         (cond [(= i n) #f] [(named (trimmed (substring text 0 i)) i) => values] [else (loop (+ i 1))]))]))

  (define (block-mark? text) (member text '(">" ">-" ">+" "|" "|-" "|+")))
  (define (texts-of numbered) (remp (lambda (t) (string=? t "")) (map (lambda (l) (trimmed (cdr l))) numbered)))

  ;; The value as one text, whatever is in it.
  (define (entry-text e)
    (define first (entry-first e))
    (define more (texts-of (entry-more e)))
    (define text
      (if (block-mark? first)
          (joined more (if (char=? (string-ref first 0) #\|) "\n" " "))
          (joined (if (string=? first "") more (cons first more)) " ")))
    (define n (string-length text))
    (if (and (>= n 2) (memv (string-ref text 0) '(#\" #\')) (char=? (string-ref text 0) (string-ref text (- n 1))))
        (substring text 1 (- n 1))
        text))

  ;; A string, a number, a boolean, a list as a vector, or a map as an alist.
  ;; Raises when it is none of these.
  (define (entry-value e)
    (define first (without-comment (entry-first e)))
    (define more (remp (lambda (l) (empty? (cdr l))) (entry-more e)))
    (define n (entry-n e))
    (cond
      [(block-mark? first) (entry-text e)]
      [(not (string=? first "")) (whole-value n (joined (cons first (map (lambda (l) (trimmed (cdr l))) more)) " "))]
      [(null? more) ""]
      [(item? (cdar more))
       (list->vector
         (map (lambda (l)
                (unless (item? (cdr l)) (wrong (car l) "each line of a list begins with -"))
                (let ([text (trimmed (cdr l))]) (whole-value (car l) (trimmed (substring text 1 (string-length text))))))
              more))]
      [else
       (map (lambda (named) (cons (car named) (entry-value (cdr named))))
            (named-entries more (lambda (n line) (wrong n "~s is no name with a value" (trimmed line)))))]))

  (define (without-comment text)
    (if (and (> (string-length text) 0) (char=? (string-ref text 0) #\#)) "" text))

  (define (skip text i)
    (if (and (< i (string-length text)) (char-whitespace? (string-ref text i))) (skip text (+ i 1)) i))

  ;; TEXT must hold one value and nothing else but a comment.
  (define (whole-value n text)
    (define end (string-length text))
    (define (after value i)
      (let ([i (skip text i)])
        (unless (or (= i end) (char=? (string-ref text i) #\#))
          (wrong n "~s stands behind a value" (substring text i end)))
        value))
    (cond
      [(= end 0) ""]
      [(memv (string-ref text 0) '(#\[ #\{ #\" #\'))
       (let-values ([(value i) (flow-value n text 0)]) (after value i))]
      [else
       (let loop ([i 0])
         (cond
           [(or (= i end)
                (and (char=? (string-ref text i) #\#) (> i 0) (char-whitespace? (string-ref text (- i 1)))))
            (plain-value (trimmed (substring text 0 i)))]
           [else (loop (+ i 1))]))]))

  (define (plain-value text)
    (define (digit? c) (char<=? #\0 c #\9))
    (define (number? text)
      (let ([digits (remv #\. (string->list text))])
        (and (pair? digits) (for-all digit? digits) (digit? (string-ref text 0)))))
    (cond
      [(string=? text "true") #t]
      [(string=? text "false") #f]
      [(and (number? text) (string->number text)) => values]
      [else text]))

  ;; Two values: what stands at I, and where it ends.
  (define (flow-value n text i)
    (define end (string-length text))
    (define (more? i) (or (< i end) (wrong n "~a has no end" text)))
    (define (separated i close)
      (let ([i (skip text i)])
        (more? i)
        (cond
          [(char=? (string-ref text i) #\,) (skip text (+ i 1))]
          [(char=? (string-ref text i) close) i]
          [else (wrong n "there is no comma before ~s" (substring text i end))])))
    (define (items i close read)
      (let loop ([i (skip text i)] [found '()])
        (more? i)
        (if (char=? (string-ref text i) close)
            (values (reverse found) (+ i 1))
            (let-values ([(item i) (read i)]) (loop (separated i close) (cons item found))))))
    (define (plain i stops)
      (let loop ([j i])
        (if (or (= j end) (memv (string-ref text j) stops))
            (values (trimmed (substring text i j)) j)
            (loop (+ j 1)))))
    (define (value i)
      (case (string-ref text i)
        [(#\[) (let-values ([(found i) (items (+ i 1) #\] value)]) (values (list->vector found) i))]
        [(#\{) (items (+ i 1) #\} named)]
        [(#\" #\') (quoted n text i)]
        [else (let-values ([(text i) (plain i '(#\, #\] #\}))]) (values (plain-value text) i))]))
    (define (named i)
      (let-values ([(name i)
                    (if (memv (string-ref text i) '(#\" #\')) (quoted n text i) (plain i '(#\: #\, #\})))])
        (let ([i (skip text i)])
          (more? i)
          (unless (char=? (string-ref text i) #\:) (wrong n "~a has no value" name))
          (let ([i (skip text (+ i 1))])
            (more? i)
            (let-values ([(found i) (value i)]) (values (cons name found) i))))))
    (value i))

  (define (quoted n text i)
    (define end (string-length text))
    (define mark (string-ref text i))
    (let loop ([i (+ i 1)] [found '()])
      (define (next k) (and (< (+ i k) end) (string-ref text (+ i k))))
      (define c (next 0))
      (cond
        [(not c) (wrong n "a quote has no end")]
        [(and (char=? c #\') (eqv? mark #\') (eqv? (next 1) #\')) (loop (+ i 2) (cons c found))]
        [(char=? c mark) (values (list->string (reverse found)) (+ i 1))]
        [(and (char=? c #\\) (char=? mark #\"))
         (case (next 1)
           [(#\n) (loop (+ i 2) (cons #\newline found))]
           [(#\t) (loop (+ i 2) (cons #\tab found))]
           [(#\" #\\ #\/) (loop (+ i 2) (cons (next 1) found))]
           [else (wrong n "\\~a is not known here" (or (next 1) ""))])]
        [else (loop (+ i 1) (cons c found))]))))
