#!chai
(plugin search)
(import (chai) (sessions) (tools))
(import (except (process) &system-error))

;; Git does both searches, as it is there wherever Chai's plugins were fetched, and knows what .gitignore leaves out.

(define %most-bytes (* 50 1024))
(define %longest-line 500)

(define (%folder call) (sessions:about (tools:call-session call) "folder"))

(define (%path call)
  (let ([path (tools:argument call "path" ".")] [home (or (getenv "HOME") "/")])
    (cond
      [(string=? path "") (%folder call)]
      [(char=? (string-ref path 0) #\/) path]
      [(and (> (string-length path) 1) (string=? (substring path 0 2) "~/")) (string-append home (substring path 1 (string-length path)))]
      [(string=? path ".") (%folder call)]
      [else (string-append (%folder call) "/" path)])))

;; As much of what git writes as is read: more than any answer to the model holds.
(define %most-read (* 4 1024 1024))
(define (%written path) (call-with-port (open-file-input-port path) port-length))
(define (%read-output path)
  (call-with-port (open-file-input-port path)
    (lambda (in)
      (let ([bytes (get-bytevector-n in %most-read)])
        (if (eof-object? bytes) ""
            (bytevector->string bytes (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace))))))))

;; Runs git in FOLDER. Gives its exit status and what it wrote. A stop ends it, and so does writing more than is read, or
;; than a program of a tool may write.
(define (%git call folder . arguments)
  (define out (format "~a/calls/~a/~a/found" sessions:folder (sessions:id (tools:call-session call)) (tools:call-id call)))
  (define (make-folders! path)
    (unless (or (string=? path "") (file-directory? path))
      (make-folders! (path-parent path))
      (guard (c [(file-directory? path) (void)]) (mkdir path #o700))))
  (make-folders! (path-parent out))
  (let* ([port (open-file-output-port out (file-options no-fail) (buffer-mode none))]
         [git (spawn-process "git" (cons* "-c" "core.quotepath=false" "-c" "color.ui=false" "-c" "core.fsmonitor=false" arguments)
                (process-options [new-session #t] [directory folder] [environment (tools:environment)] [stdin 'null]
                  [stdout port] [stderr 'stdout]))])
    (close-port port)
    (dynamic-wind
      void
      (lambda ()
        (let wait ([ms 2])
          (let ([status (process-status git)] [size (%written out)])
            (cond
              [(> size (tools:most-output))
               (errorf #f "git was stopped as its output passed ~a bytes; search for less, or in a smaller folder"
                 (tools:most-output))]
              ;; What is read is all that an answer can hold.
              [(> size %most-read) (values 0 (%read-output out))]
              [status (values (exit-status-code status) (%read-output out))]
              [else (sleep (make-time 'time-duration (* ms 1000000) 0)) (wait (min 50 (* ms 2)))]))))
      (lambda ()
        (unless (process-status git) (process-kill! git) (process-wait git))
        (delete-file out)))))

;; Whether FOLDER is in a repository that does not leave it out. What is left out is searched as folders without one are.
(define (%repository? call folder)
  (let-values ([(status said) (%git call folder "rev-parse" "--is-inside-work-tree")])
    (and (= status 0)
         (let-values ([(ignored said) (%git call folder "check-ignore" "-q" ".")]) (not (= ignored 0))))))

(define (%pathspec glob)
  ;; A pattern without a slash is about names at any depth.
  (string-append ":(glob)" (if (memv #\/ (string->list glob)) "" "**/") glob))

(define (%split text separator)
  (let loop ([i 0] [from 0] [found '()])
    (cond
      [(= i (string-length text)) (reverse (if (= from i) found (cons (substring text from i) found)))]
      [(char=? (string-ref text i) separator) (loop (+ i 1) (+ i 1) (cons (substring text from i) found))]
      [else (loop (+ i 1) from found)])))

;; Whether a line of git grep's is a match, which has NAME:NUMBER:, and not the context of one, which has NAME-NUMBER-.
(define (%match? line)
  (define n (string-length line))
  (let loop ([i 0])
    (and (< i n)
         (if (char=? (string-ref line i) #\:)
             (let digits ([j (+ i 1)])
               (cond
                 [(and (< j n) (char-numeric? (string-ref line j))) (digits (+ j 1))]
                 [(and (> j (+ i 1)) (< j n) (char=? (string-ref line j) #\:)) #t]
                 [else (loop (+ i 1))]))
             (loop (+ i 1))))))

;; The lines up to MOST-MATCHES matches and the byte limit, and notices of what was left out.
(define (%cut lines most-matches match? what)
  (let loop ([lines lines] [matches 0] [bytes 0] [taken '()] [long? #f])
    (define (done notices)
      (let ([notices (if long? (append notices (list (format "Some lines truncated to ~a chars. Use read tool to see full lines" %longest-line))) notices)])
        (string-append (apply string-append (map (lambda (l) (string-append l "\n")) (reverse taken)))
          (if (null? notices) "" (format "\n[~{~a~^. ~}]" notices)))))
    (cond
      [(null? lines) (done '())]
      [(and (match? (car lines)) (= matches most-matches))
       (done (list (format "~a ~a limit reached. Use limit=~a for more, or refine pattern" most-matches what (* 2 most-matches))))]
      [else
       (let* ([long (> (string-length (car lines)) %longest-line)]
              [line (if long (string-append (substring (car lines) 0 %longest-line) "... [truncated]") (car lines))]
              [bytes (+ bytes (bytevector-length (string->utf8 line)) 1)])
         (if (> bytes %most-bytes)
             (done (list "50.0KB limit reached"))
             (loop (cdr lines) (if (match? (car lines)) (+ matches 1) matches) bytes (cons line taken) (or long? long))))])))

(define (%limit call default)
  (let ([limit (tools:argument call "limit" default)])
    (unless (> limit 0) (errorf #f "limit must be above 0"))
    limit))

(define (%grep call)
  (let* ([path (%path call)]
         [folder? (file-directory? path)]
         [folder (if folder? path (path-parent path))])
    (unless (file-exists? path) (errorf #f "Path not found: ~a" path))
    (let*-values ([(glob) (tools:argument call "glob")]
                  [(context) (tools:argument call "context" 0)]
                  [(status said)
                   (apply %git call folder
                     (append (list "grep" "-n" "-I" "--no-column")
                       (if (%repository? call folder) '("--untracked") '("--no-index" "--exclude-standard"))
                       (if (tools:argument call "ignoreCase") '("-i") '())
                       (list (if (tools:argument call "literal") "-F" "-E"))
                       (if (> context 0) (list "-C" (number->string context)) '())
                       (list "-e" (tools:argument call "pattern") "--"
                         (cond
                           [(not folder?) (string-append ":(literal)" (path-last path))]
                           [glob (%pathspec glob)]
                           [else "."]))))])
      (case status
        [(0) (%cut (%split said #\newline) (%limit call 100) %match? "matches")]
        [(1) "No matches found"]
        [else (tools:failed said)]))))

;; A repository with nothing in it, with which git lists what a folder without one holds and leaves out what it ignores.
(define (%empty-repository call folder)
  (define path (string-append sessions:folder "/empty-repository"))
  (unless (file-directory? path)
    ;; Made aside and put in its place whole, as two calls can do this at one time and Chai can end in the middle.
    (let ([new (format "~a.~a.~a" path (get-process-id) (get-thread-id))])
      (let-values ([(status said) (%git call folder "init" "-q" "--bare" new)])
        (unless (= status 0) (errorf #f "git init failed: ~a" said)))
      (guard (c [(file-directory? path) (void)]) (rename-file new path))))
  path)

(define (%find call)
  (let ([path (%path call)])
    (unless (file-directory? path) (errorf #f "Not a folder: ~a" path))
    (let-values ([(status said)
                  (apply %git call path
                    (append
                      (if (%repository? call path)
                          '("ls-files" "-z" "--cached" "--others" "--exclude-standard" "--deduplicate")
                          (list (string-append "--git-dir=" (%empty-repository call path)) "--work-tree=." "ls-files" "-z"
                            "--others" "--exclude-standard"))
                      (list "--" (%pathspec (tools:argument call "pattern")))))])
      (if (= status 0)
          (let ([found (list-sort string<? (filter (lambda (name) (file-exists? (string-append path "/" name))) (%split said #\nul)))])
            (if (null? found) "No files found matching pattern" (%cut found (%limit call 1000) (lambda (line) #t) "results")))
          (tools:failed said)))))

(tools:add! "grep"
  "Search file contents for a pattern. Returns matching lines with file paths and line numbers. Respects .gitignore. Output is \
   truncated to 100 matches or 50KB (whichever is hit first). Long lines are truncated to 500 chars."
  '(("pattern" "string" "Search pattern (regex or literal string)")
    ("path" "string" "Directory or file to search (default: current directory)" optional)
    ("glob" "string" "Filter files by glob pattern relative to path, e.g. 'src/**/*.ts'. Without '/', e.g. '*.ts', it matches \
                      file names at any depth" optional)
    ("ignoreCase" "boolean" "Case-insensitive search (default: false)" optional)
    ("literal" "boolean" "Treat pattern as literal string instead of regex (default: false)" optional)
    ("context" "integer" "Number of lines to show before and after each match (default: 0)" optional)
    ("limit" "integer" "Maximum number of matches to return (default: 100)" optional))
  %grep %grep #f)
(tools:add! "find"
  "Search for files by glob pattern. Returns matching file paths relative to the search directory. Respects .gitignore. \
   Output is truncated to 1000 results or 50KB (whichever is hit first)."
  '(("pattern" "string" "Glob pattern to match files, e.g. '*.ts', '**/*.json', or 'src/**/*.spec.ts'")
    ("path" "string" "Directory to search in (default: current directory)" optional)
    ("limit" "integer" "Maximum number of results (default: 1000)" optional))
  %find %find #f)
