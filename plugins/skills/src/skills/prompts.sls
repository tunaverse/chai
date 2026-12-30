(library (skills prompts)
  (export prompt? prompt-name prompt-description prompt-hint prompt-path prompts-in expand-prompt)
  (import (chezscheme) (only (skills files) head-fields head-value))

  ;; A prompt file is read and filled in as Pi reads and fills in its prompt templates, so that one file serves both.
  (define-record-type prompt (nongenerative) (sealed #t) (fields name description hint path))

  (define (%blank? c) (or (char-whitespace? c) (char=? c #\xfeff)))
  (define (%skip text from)
    (if (and (< from (string-length text)) (%blank? (string-ref text from))) (%skip text (+ from 1)) from))
  (define (%trim text)
    (let* ([from (%skip text 0)]
           [to (let loop ([i (string-length text)])
                 (if (and (> i from) (%blank? (string-ref text (- i 1)))) (loop (- i 1)) i))])
      (substring text from to)))

  (define (%begins? text at start)
    (let ([end (+ at (string-length start))])
      (and (<= end (string-length text)) (string=? (substring text at end) start))))

  ;; Without the mark of its byte order, and with its lines ended by a newline alone.
  (define (%whole path)
    (let ([text (call-with-input-file path get-string-all)])
      (if (eof-object? text)
          ""
          (let-values ([(out get) (open-string-output-port)])
            (let ([n (string-length text)])
              (do ([i (if (char=? (string-ref text 0) #\xfeff) 1 0) (+ i 1)]) ((= i n) (get))
                (let ([c (string-ref text i)])
                  (cond
                    [(not (char=? c #\return)) (put-char out c)]
                    [(not (and (< (+ i 1) n) (char=? (string-ref text (+ i 1)) #\newline)))
                     (put-char out #\newline)]))))))))

  (define (%lines text)
    (let loop ([i (string-length text)] [end (string-length text)] [found '()])
      (cond
        [(= i 0) (cons (substring text 0 end) found)]
        [(char=? (string-ref text (- i 1)) #\newline) (loop (- i 1) (- i 1) (cons (substring text i end) found))]
        [else (loop (- i 1) end found)])))

  ;; Two values: the lines of the head, none without one, and the text after it, which is trimmed only then.
  (define (%parts text)
    (let ([end (and (%begins? text 0 "---")
                    (let loop ([i 3])
                      (cond [(%begins? text i "\n---") i] [(< i (string-length text)) (loop (+ i 1))] [else #f])))])
      (if end
          (values (if (> end 4) (%lines (substring text 4 end)) '())
            (%trim (substring text (+ end 4) (string-length text))))
          (values '() text))))

  ;; A value of the head that YAML reads as a text, or #f: [focus], unquoted, is a list.
  (define (%field fields name)
    (let ([found (assoc name fields)])
      (and found
           (not (memv (%first (cadr found)) '(#\[ #\{)))
           (let ([value (head-value (cdr found))]) (and (not (string=? value "")) value)))))
  (define (%first text) (and (> (string-length text) 0) (string-ref text 0)))

  (define (%first-line body)
    (let ([line (find (lambda (line) (not (string=? (%trim line) ""))) (%lines body))])
      (cond
        [(not line) ""]
        [(> (string-length line) 60) (string-append (substring line 0 60) "...")]
        [else line])))

  (define (%read name path)
    (let-values ([(head body) (%parts (%whole path))])
      (let ([fields (head-fields head)])
        (make-prompt name (or (%field fields "description") (%first-line body)) (%field fields "argument-hint") path))))

  (define (%files folder complain)
    (if (file-directory? folder)
        (guard (c [(i/o-error? c) (complain (format "~a cannot be read" folder)) '()])
          (filter values
            (map (lambda (file)
                   (let ([path (string-append folder "/" file)])
                     (and (> (string-length file) 3) (string=? (path-extension file) "md") (file-regular? path)
                          (cons (path-root file) path))))
              (sort string<? (directory-list folder)))))
        '()))

  (define (prompts-in folders complain)
    "The prompts in FOLDERS, the nearest first: of two with one name that of the folder named first. COMPLAIN is called
with what is wrong with a file, or says which of two was left out."
    (let loop ([files (apply append (map (lambda (folder) (%files folder complain)) folders))]
               [named (make-hashtable string-hash string=?)] [found '()])
      (if (null? files)
          (reverse found)
          (let* ([name (caar files)] [path (cdar files)]
                 [prompt (guard (c [(i/o-error? c) (complain (format "~a cannot be read" path)) #f])
                           (%read name path))]
                 [other (and prompt (hashtable-ref named name #f))])
            (cond
              [(not prompt) (loop (cdr files) named found)]
              [other
               ;; The same file reached by a link, or a copy of it, is no second prompt.
               (unless (equal? (%whole path) (%whole (prompt-path other)))
                 (complain (format "two prompts are named ~a; ~a is taken, not ~a" name (prompt-path other) path)))
               (loop (cdr files) named found)]
              [else
               (hashtable-set! named name prompt)
               (loop (cdr files) named (cons prompt found))])))))

  ;; What is typed after a prompt's name, split at blanks. A quote groups only where it begins a word, so that an
  ;; apostrophe stays text, and so does a quote that nothing closes.
  (define (%arguments text)
    (define n (string-length text))
    (define words '())
    (define word '())
    (define begun? #f)
    (define open #f)
    (define opened 0)
    (define (take! c) (set! word (cons c word)) (set! begun? #t))
    (define (end!)
      (when begun?
        (set! words (cons (list->string (reverse word)) words))
        (set! word '())
        (set! begun? #f)))
    (let loop ([i 0])
      (if (< i n)
          (let* ([c (string-ref text i)]
                 [i (cond
                      [(not open)
                       (cond
                         [(and (memv c '(#\" #\')) (not begun?)) (set! open c) (set! opened i) (set! begun? #t)]
                         [(char-whitespace? c) (end!)]
                         [else (take! c)])
                       i]
                      [(and (char=? c #\\) (< (+ i 1) n) (char=? (string-ref text (+ i 1)) open))
                       (take! open)
                       (+ i 1)]
                      [(char=? c open) (set! open #f) i]
                      [else (take! c) i])])
            (if (and open (= i (- n 1)))
                (begin
                  (set! open #f)
                  (set! word (list (string-ref text opened)))
                  (loop (+ opened 1)))
                (loop (+ i 1))))
          (begin (end!) (reverse words)))))

  (define (%digit? c) (and (char<=? #\0 c) (char<=? c #\9)))
  (define (%digits-end text from)
    (if (and (< from (string-length text)) (%digit? (string-ref text from))) (%digits-end text (+ from 1)) from))

  ;; TEXT with $1, $@, $ARGUMENTS, ${1:-default}, ${@:-default}, ${@:N} and ${@:N:L} filled in from WORDS. What is
  ;; put in is not looked at again.
  (define (%filled text words)
    (define n (string-length text))
    (define (joined from count)
      (let* ([rest (list-tail words (min from (length words)))]
             [rest (if count (list-head rest (min count (length rest))) rest)])
        (if (null? rest)
            ""
            (fold-left (lambda (made word) (string-append made " " word)) (car rest) (cdr rest)))))
    (define (word number) (if (<= 1 number (length words)) (list-ref words (- number 1)) ""))
    ;; The end of $@, $ARGUMENTS or $N's name at FROM, or #f.
    (define (name-end from)
      (cond
        [(%begins? text from "ARGUMENTS") (+ from 9)]
        [(%begins? text from "@") (+ from 1)]
        [else (let ([end (%digits-end text from)]) (and (> end from) end))]))
    (define (value name)
      (if (member name '("@" "ARGUMENTS")) (joined 0 #f) (word (string->number name))))
    ;; Two values: what stands for the form that begins with the $ at AT, and where it ends, or #f and #f.
    (define (form at)
      (define (none) (values #f #f))
      (cond
        [(and (%begins? text at "${")
              (let ([end (name-end (+ at 2))])
                (and end (%begins? text end ":-")
                     (let close ([i (+ end 2)])
                       (cond
                         [(= i n) #f]
                         [(char=? (string-ref text i) #\}) (cons end i)]
                         [else (close (+ i 1))])))))
         => (lambda (found)
              (let ([given (value (substring text (+ at 2) (car found)))])
                (values (if (string=? given "") (substring text (+ (car found) 2) (cdr found)) given)
                  (+ (cdr found) 1))))]
        [(%begins? text at "${@:")
         (let* ([from (+ at 4)] [end (%digits-end text from)]
                [counted? (and (> end from) (%begins? text end ":"))]
                [last (if counted? (%digits-end text (+ end 1)) end)])
           (if (and (> end from) (or (not counted?) (> last (+ end 1))) (%begins? text last "}"))
               (values
                 (joined (max 0 (- (string->number (substring text from end)) 1))
                   (and counted? (string->number (substring text (+ end 1) last))))
                 (+ last 1))
               (none)))]
        [(name-end (+ at 1)) => (lambda (end) (values (value (substring text (+ at 1) end)) end))]
        [else (none)]))
    (let-values ([(out get) (open-string-output-port)])
      (let loop ([i 0])
        (if (= i n)
            (get)
            (let-values ([(made end) (if (char=? (string-ref text i) #\$) (form i) (values #f #f))])
              (cond
                [made (put-string out made) (loop end)]
                [else (put-char out (string-ref text i)) (loop (+ i 1))]))))))

  (define (expand-prompt prompts text)
    "What \"/NAME words\" stands for: the text of the prompt NAME of PROMPTS with the words filled in, or #f when TEXT
calls none of them."
    (let ([n (string-length text)])
      (and (> n 1) (char=? (string-ref text 0) #\/)
           (let* ([end (let loop ([i 1]) (if (or (= i n) (char-whitespace? (string-ref text i))) i (loop (+ i 1))))]
                  [name (substring text 1 end)]
                  [prompt (find (lambda (prompt) (string=? (prompt-name prompt) name)) prompts)])
             (and prompt
                  (let-values ([(head body) (%parts (%whole (prompt-path prompt)))])
                    (%filled body (%arguments (substring text (%skip text end) n))))))))))
