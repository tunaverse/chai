;;; What the model is told at the start of a context: who it is, what the
;;; user's and the project's AGENTS.md say, and which skills there are.
(library (chez-agent instructions)
  (export introduction agents-files skills-list read-skill)
  (import (chezscheme) (agent plugin))

  (define (introduction session)
    (let ([now (current-date)])
      (format
        "You are an agent that works for a user on their computer, with the tools you are given. The session's folder is ~a, and relative paths start there. When the session began it was ~4,'0d-~2,'0d-~2,'0d. The system is ~a.~a"
        (session-folder session) (date-year now) (date-month now) (date-day now)
        (if (memq (machine-type) '(ta6osx tarm64osx)) "macOS" "Linux")
        "\n\nDo what is asked and nothing more. Read a file before you change it. Say plainly what you did and what did not work.")))

  (define (join . parts) (fold-left (lambda (a b) (string-append a "/" b)) (car parts) (cdr parts)))

  (define (joined texts)
    (and (pair? texts)
         (fold-left (lambda (whole text) (string-append whole "\n\n" text)) (car texts) (cdr texts))))

  (define (file-text path)
    (let ([text (call-with-port
                  (open-file-input-port path (file-options) (buffer-mode block)
                    (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace)))
                  get-string-all)])
      (if (eof-object? text) "" text)))

  ;; The folder and all that it is in, the outermost first.
  (define (folders-to folder)
    (let loop ([folder folder] [found '()])
      (let ([parent (path-parent folder)])
        (if (or (string=? parent folder) (string=? parent ""))
            (cons folder found)
            (loop parent (cons folder found))))))

  (define (in folder name) (if (string=? folder "/") (string-append "/" name) (join folder name)))

  (define (agents-files settings-folder)
    (lambda (session)
      (joined
        (map (lambda (path) (format "Instructions from ~a:\n\n~a" path (file-text path)))
             (filter file-exists?
               (map (lambda (folder) (in folder "AGENTS.md"))
                    (cons settings-folder (folders-to (session-folder session)))))))))

  ;; ---------------------------------------------------------------- skills

  (define (lines text)
    (call-with-port (open-input-string text)
      (lambda (in)
        (let loop ([found '()])
          (let ([line (get-line in)])
            (if (eof-object? line) (reverse found) (loop (cons (without-return line) found))))))))
  (define (without-return line)
    (let ([n (string-length line)])
      (if (and (> n 0) (char=? (string-ref line (- n 1)) #\return)) (substring line 0 (- n 1)) line)))

  (define (trimmed text)
    (let* ([n (string-length text)]
           [start (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref text i))) (loop (+ i 1)) i))]
           [end (let loop ([i n]) (if (and (> i start) (char-whitespace? (string-ref text (- i 1)))) (loop (- i 1)) i))])
      (substring text start end)))

  (define (indented? line) (and (> (string-length line) 0) (memv (string-ref line 0) '(#\space #\tab)) #t))

  (define (colon-in line)
    (let ([n (string-length line)])
      (let loop ([i 0]) (cond [(= i n) #f] [(char=? (string-ref line i) #\:) i] [else (loop (+ i 1))]))))

  ;; The values of the front matter's own keys, as strings. Of YAML it knows
  ;; what skills use: a plain or quoted value, and one that goes on over
  ;; indented lines, after a > or | or without one.
  (define (front-matter text)
    (define (unquoted value)
      (let ([n (string-length value)])
        (if (and (>= n 2) (memv (string-ref value 0) '(#\" #\'))
                 (char=? (string-ref value 0) (string-ref value (- n 1))))
            (substring value 1 (- n 1))
            value)))
    (define (block-mark? value) (member value '(">" ">-" ">+" "|" "|-" "|+")))
    (define (value-of first more)
      (let* ([parts (map trimmed (if (block-mark? first) more (cons first more)))]
             [parts (remp (lambda (part) (string=? part "")) parts)])
        (unquoted
          (if (null? parts)
              ""
              (fold-left (lambda (a b) (string-append a " " b)) (car parts) (cdr parts))))))
    (define all (lines text))
    (if (and (pair? all) (string=? (trimmed (car all)) "---"))
        (let loop ([rest (cdr all)] [found '()])
          (cond
            [(or (null? rest) (string=? (trimmed (car rest)) "---")) found]
            [(and (not (indented? (car rest))) (colon-in (car rest)))
             => (lambda (at)
                  (let more ([after (cdr rest)] [value '()])
                    (if (and (pair? after) (or (indented? (car after)) (string=? (car after) "")))
                        (more (cdr after) (cons (car after) value))
                        (loop after
                          (cons
                            (cons (trimmed (substring (car rest) 0 at))
                              (value-of
                                (trimmed (substring (car rest) (+ at 1) (string-length (car rest))))
                                (reverse value)))
                            found)))))]
            [else (loop (cdr rest) found)]))
        '()))

  ;; (name . description), or #f for one that has no description, or that
  ;; only its user may begin.
  (define (read-skill path)
    (let* ([fields (front-matter (file-text path))] [description (assoc "description" fields)])
      (and description (not (string=? (cdr description) ""))
           (not (equal? (assoc "disable-model-invocation" fields) '("disable-model-invocation" . "true")))
           (cons
             (cond [(assoc "name" fields) => cdr] [else (path-last (path-parent path))])
             (cdr description)))))

  (define (skills-in folder)
    (if (file-directory? folder)
        (filter file-exists?
          (map (lambda (name) (join folder name "SKILL.md")) (sort string<? (directory-list folder))))
        '()))

  ;; Of two with one name, the one nearer to the session's folder counts.
  (define (skills-list folders)
    (lambda (session)
      (let loop ([paths
                  (apply append
                    (map skills-in
                      (append
                        (reverse
                          (map (lambda (folder) (in folder ".agents/skills"))
                            (folders-to (session-folder session))))
                        folders)))]
                 [names '()] [told '()])
        (cond
          [(null? paths)
           (and (pair? told)
                (string-append
                  "Skills are instructions for particular work. When a task matches the description of one, read its file first. Paths in it start at its folder.\n\n"
                  (joined (reverse told))))]
          [(read-skill (car paths))
           => (lambda (skill)
                (if (member (car skill) names)
                    (loop (cdr paths) names told)
                    (loop (cdr paths) (cons (car skill) names)
                      (cons (format "~a: ~a\n~a" (car skill) (cdr skill) (car paths)) told))))]
          [else (loop (cdr paths) names told)])))))
