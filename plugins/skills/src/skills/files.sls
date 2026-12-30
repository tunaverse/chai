(library (skills files)
  (export skill? skill-name skill-description skill-path skill-manual? skills-in skill-text head-fields head-value)
  (import (chezscheme))

  ;; manual: only the user calls it, and the model is not told of it.
  (define-record-type skill (nongenerative) (sealed #t) (fields name description path manual))
  (define (skill-manual? skill) (skill-manual skill))

  (define (%blank? c) (and (memv c '(#\space #\tab #\return #\newline)) #t))
  (define (%trim text)
    (let* ([n (string-length text)]
           [from (let loop ([i 0]) (if (and (< i n) (%blank? (string-ref text i))) (loop (+ i 1)) i))]
           [to (let loop ([i n]) (if (and (> i from) (%blank? (string-ref text (- i 1)))) (loop (- i 1)) i))])
      (substring text from to)))

  ;; The next line without a mark of its byte order and without what ends a line elsewhere.
  (define (%line in)
    (let ([line (get-line in)])
      (if (eof-object? line)
          line
          (let* ([n (string-length line)]
                 [from (if (and (> n 0) (char=? (string-ref line 0) #\xfeff)) 1 0)]
                 [to (if (and (> n from) (char=? (string-ref line (- n 1)) #\return)) (- n 1) n)])
            (substring line from to)))))

  ;; The lines between the line --- that begins the file and the next, after which IN is left, or #f.
  (define (%head in)
    (define (mark? line) (and (string? line) (string=? (%trim line) "---")))
    (and (mark? (%line in))
         (let loop ([lines '()])
           (let ([line (%line in)])
             (cond
               [(eof-object? line) #f]
               [(mark? line) (reverse lines)]
               [else (loop (cons line lines))])))))

  ;; (key part ...) for each key at the margin: what follows its colon, and the lines indented under it.
  (define (head-fields lines)
    (define (colon line)
      (let loop ([i 0])
        (cond
          [(= i (string-length line)) #f]
          [(char=? (string-ref line i) #\:) i]
          [else (loop (+ i 1))])))
    (let loop ([lines lines] [found '()])
      (if (null? lines)
          (map (lambda (field) (cons (car field) (reverse (cdr field)))) found)
          (let ([line (car lines)])
            (cond
              [(or (string=? (%trim line) "") (%blank? (string-ref line 0)))
               (if (null? found)
                   (loop (cdr lines) found)
                   (loop (cdr lines) (cons (cons* (caar found) (%trim line) (cdar found)) (cdr found))))]
              [(colon line)
               => (lambda (i)
                    (loop (cdr lines)
                      (cons (list (substring line 0 i) (%trim (substring line (+ i 1) (string-length line)))) found)))]
              [else (loop (cdr lines) found)])))))

  ;; The text of a quoted value, from after its first quote to its last.
  (define (%unquoted text quote)
    (define n (string-length text))
    (define-values (out get) (open-string-output-port))
    (let loop ([i 1])
      (when (< i n)
        (let ([c (string-ref text i)] [next (and (< (+ i 1) n) (string-ref text (+ i 1)))])
          (cond
            [(and (char=? c #\') (char=? quote #\') (eqv? next #\')) (put-char out c) (loop (+ i 2))]
            [(char=? c quote) (void)]
            [(and (char=? c #\\) (char=? quote #\") next)
             (let ([code (and (char=? next #\u) (<= (+ i 6) n) (string->number (substring text (+ i 2) (+ i 6)) 16))])
               (cond
                 [(and code (not (<= #xd800 code #xdfff))) (put-char out (integer->char code)) (loop (+ i 6))]
                 [else (put-char out (case next [(#\n) #\newline] [(#\t) #\tab] [else next])) (loop (+ i 2))]))]
            [else (put-char out c) (loop (+ i 1))]))))
    (get))

  ;; The value of a field as YAML reads it, on one line. What is not YAML, such as a plain value with ": " in it, is
  ;; taken as it stands, since other agents load such skills.
  (define (head-value parts)
    (define (first-of text) (and (> (string-length text) 0) (string-ref text 0)))
    (let* ([block? (and (memv (first-of (car parts)) '(#\> #\|)) #t)]
           [kept (remp (lambda (part) (string=? part "")) (if block? (cdr parts) parts))]
           [text (if (null? kept)
                     ""
                     (fold-left (lambda (text part) (string-append text " " part)) (car kept) (cdr kept)))])
      (if (and (not block?) (memv (first-of text) '(#\" #\')))
          (%unquoted text (first-of text))
          text)))

  (define (%read path)
    (call-with-input-file path
      (lambda (in)
        (let* ([head (%head in)] [fields (if head (head-fields head) '())])
          (define (field name) (let ([found (assoc name fields)]) (and found (head-value (cdr found)))))
          (let ([name (field "name")] [description (field "description")])
            (and description (not (string=? description ""))
                 (make-skill (if (and name (not (string=? name ""))) name (path-last (path-parent path)))
                   description path (equal? (field "disable-model-invocation") "true"))))))))

  (define (skill-text path)
    "What the file PATH of a skill says after its head."
    (call-with-input-file path
      (lambda (in)
        (%head in)
        (let ([text (get-string-all in)]) (if (eof-object? text) "" (%trim text))))))

  ;; The files SKILL.md in FOLDER and below, none below a folder that has one. The depth ends a loop of links.
  (define (%files folder complain)
    (let walk ([folder folder] [depth 0])
      (let ([file (string-append folder "/SKILL.md")])
        (cond
          [(file-regular? file) (list file)]
          [(and (< depth 6) (file-directory? folder))
           (guard (c [(i/o-error? c) (complain (format "~a cannot be read" folder)) '()])
             (apply append
               (map (lambda (name) (walk (string-append folder "/" name) (+ depth 1)))
                 (sort string<?
                   (remp (lambda (name) (or (char=? (string-ref name 0) #\.) (string=? name "node_modules")))
                     (directory-list folder))))))]
          [else '()]))))

  (define (%whole path) (call-with-input-file path get-string-all))

  (define (skills-in folders complain)
    "The skills in FOLDERS, the nearest first: of two with one name that of the folder named first. COMPLAIN is called
with what is wrong with a file, or says which of two was left out."
    (let loop ([files (apply append (map (lambda (folder) (%files folder complain)) folders))]
               [named (make-hashtable string-hash string=?)] [found '()])
      (if (null? files)
          (reverse found)
          (let* ([path (car files)]
                 [skill (guard (c [(i/o-error? c) (complain (format "~a cannot be read" path)) #f])
                          (or (%read path) (begin (complain (format "~a has no description" path)) #f)))]
                 [other (and skill (hashtable-ref named (skill-name skill) #f))])
            (cond
              [(not skill) (loop (cdr files) named found)]
              [other
               ;; The same file reached by a link, or a copy of it, is no second skill.
               (unless (equal? (%whole path) (%whole (skill-path other)))
                 (complain
                   (format "two skills are named ~a; ~a is taken, not ~a" (skill-name skill) (skill-path other) path)))
               (loop (cdr files) named found)]
              [else
               (hashtable-set! named (skill-name skill) skill)
               (loop (cdr files) named (cons skill found))]))))))
