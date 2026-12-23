;;; For agents without a shell. What Git is told to ignore is left out, and so
;;; is Git's own folder.
(library (chai tools search)
  (export grep-tool find-tool ls-tool)
  (import (except (chezscheme) process) (process) (host) (chai plugin) (chai paths) (chai rules))

  (define (place call)
    (let ([path (or (call-argument call "path") "")])
      (unless (string? path) (error 'path "path must be a string"))
      (let ([path (path-for call path)])
        (unless (file-exists? path) (error 'path "there is no such file or folder" path))
        path)))

  (define (count call name default)
    (let ([value (call-argument call name)])
      (cond
        [(not value) default]
        [(and (fixnum? value) (fx> value 0)) value]
        [else (error 'search (string-append name " must be a whole number above 0"))])))
  (define (text call name)
    (let ([value (call-argument call name)])
      (unless (and (string? value) (not (string=? value ""))) (error 'search (string-append name " must be a string")))
      value))

  (define (milliseconds ms) (make-time 'time-duration (* 1000000 ms) 0))

  ;; More than any answer shows.
  (define most-output (* 4 1024 1024))

  ;; Whoever asks about a folder that its repository ignores wants what is in
  ;; it, so there Git is kept from finding that repository.
  (define (environment-in call folder)
    (define usual (call-environment call))
    (let-values ([(status bytes) (run-git call usual folder "check-ignore" "-q" ".")])
      (if (= status 0) (cons (cons "GIT_CEILING_DIRECTORIES" (path-parent (real-path folder))) usual) usual)))

  ;; Runs Git in FOLDER. Two values: its exit status, and the bytes it wrote.
  ;; What a folder's own configuration would have Git run is turned off.
  (define (run-git call environment folder . arguments)
    (define path (string-append (call-work-folder call) "/found"))
    (when (file-exists? path) (delete-file path))
    (let* ([out (host-open-new-file path #o600 (buffer-mode none))]
           [git
            (guard (c [#t (close-port out) (error 'search "git, which this needs, cannot be started")])
              (spawn-process "git" (cons* "-c" "core.fsmonitor=false" "-c" "color.ui=false" arguments)
                (process-options [new-session #t] [directory folder] [environment environment] [stdin 'null]
                  [stdout out] [stderr 'null])))])
      (close-port out)
      (let loop ()
        (define status (process-wait git (milliseconds 20)))
        (cond
          [status (values (exit-status-code status) (bytes-in path))]
          [(or (call-cancelled? call) (> (size-of path) most-output))
           (process-kill! git)
           (process-wait git)
           (when (call-cancelled? call) (error 'search "it was stopped"))
           (values 0 (bytes-in path))]
          [else (loop)]))))

  (define (size-of path) (call-with-port (open-file-input-port path) port-length))
  (define (bytes-in path)
    (let ([bytes (call-with-port (open-file-input-port path) (lambda (in) (get-bytevector-n in most-output)))])
      (if (eof-object? bytes) (bytevector) bytes)))
  (define (decoded bytes)
    (bytevector->string bytes (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace))))

  (define (split text separator)
    (let loop ([i 0] [from 0] [found '()])
      (cond
        [(= i (string-length text)) (reverse (if (= from i) found (cons (substring text from i) found)))]
        [(char=? (string-ref text i) separator) (loop (+ i 1) (+ i 1) (cons (substring text from i) found))]
        [else (loop (+ i 1) from found)])))

  (define (shown lines limit what)
    (if (> (length lines) limit)
        (format "~{~a\n~}[There are more than ~a ~a. Ask for less, or give a larger limit.]" (list-head lines limit) limit what)
        (format "~{~a\n~}" lines)))

  ;;; ---------------------------------------------------------------- grep

  (define longest-line 500)
  (define (shortened line)
    (if (> (string-length line) longest-line)
        (string-append (substring line 0 longest-line) " [the rest of the line is left out]")
        line))

  ;; A pattern without a slash is about names at any depth.
  (define (about-names? pattern) (not (memv #\/ (string->list pattern))))

  (define (grep call)
    (define path (place call))
    (define folder? (file-directory? path))
    (define limit (count call "limit" 100))
    (define glob (call-argument call "glob"))
    (define folder (if folder? path (path-parent path)))
    (define environment (environment-in call folder))
    (define forbidden? (kept-from call))
    ;; HOW is what to print, and WITHOUT the names of files to leave out.
    (define (search how without)
      (apply run-git call environment folder
        (append (list "grep" "--no-index" "--exclude-standard" "-I" "--full-name" (if (call-argument call "literal") "-F" "-E"))
          (if (call-argument call "ignore-case") '("-i") '())
          how
          (list "-e" (text call "pattern") "--"
            (cond
              [(not folder?) (string-append ":(literal)" (path-last path))]
              [(not glob) "."]
              [else (string-append ":(glob)" (if (about-names? (text call "glob")) "**/" "") glob)]))
          (map (lambda (name) (string-append ":(exclude,literal)" name)) without))))
    (define (names-of-forbidden)
      (let-values ([(status bytes) (search '("-l" "-z") '())])
        (when (>= (bytevector-length bytes) most-output) (error 'grep "too many files match, so look in fewer"))
        (if (= status 0) (filter (lambda (name) (forbidden? (in-folder folder name))) (split (decoded bytes) #\nul)) '())))
    ;; Said whether one matches or not, or it would tell what is in them.
    (define (told text) (if forbidden? (string-append text "\n[Files that a rule keeps from you are left out.]") text))
    (define-values (status bytes)
      (search
        (append '("-n" "--no-column") (if (call-argument call "context") (list "-C" (number->string (count call "context" 1))) '()))
        (if forbidden? (names-of-forbidden) '())))
    (cond
      [(= status 0) (done (told (shown (map shortened (split (decoded bytes) #\newline)) limit "lines")))]
      [(= status 1) (done (told "Nothing matches."))]
      [else (failed "The pattern is not a regular expression that grep -E knows. With literal it is taken as it stands.")]))

  ;;; ---------------------------------------------------------------- find

  ;; The files in FOLDER, their paths beginning with PREFIX. A repository
  ;; inside another is only named by it, so it is asked itself.
  (define (files-in call environment folder prefix)
    (define (inside name) (string-append prefix name))
    (when (call-cancelled? call) (error 'search "it was stopped"))
    (let-values ([(status bytes) (run-git call environment folder "ls-files" "-z" "--cached" "--others" "--exclude-standard" "--deduplicate" ".")])
      (if (= status 0)
          (apply append
            (map (lambda (name)
                   (let* ([name (if (char=? (string-ref name (- (string-length name) 1)) #\/) (substring name 0 (- (string-length name) 1)) name)]
                          [path (in-folder folder name)])
                     (cond
                       [(and (file-directory? path) (not (file-symbolic-link? path))) (files-in call environment path (inside (string-append name "/")))]
                       [(or (file-exists? path) (file-symbolic-link? path)) (list (inside name))]
                       [else '()])))
                 (split (decoded bytes) #\nul)))
          (apply append
            (map (lambda (name)
                   (let ([path (in-folder folder name)])
                     (cond
                       [(string=? name ".git") '()]
                       [(and (file-directory? path) (not (file-symbolic-link? path))) (files-in call environment path (inside (string-append name "/")))]
                       [else (list (inside name))])))
                 (guard (c [(i/o-error? c) '()]) (directory-list folder)))))))

  (define (find-files call)
    (define path (place call))
    (define pattern (text call "pattern"))
    (define limit (count call "limit" 1000))
    (unless (file-directory? path) (error 'find "this is not a folder" path))
    (let ([found
           (filter (lambda (name) (matches? pattern (if (about-names? pattern) (path-last name) name))) (files-in call (environment-in call path) path ""))])
      (done (if (null? found) "Nothing matches." (shown (sort string<? found) limit "files")))))

  ;;; ---------------------------------------------------------------- ls

  (define (list-folder call)
    (define path (place call))
    (unless (file-directory? path) (error 'ls "this is not a folder" path))
    (let ([names
           (map (lambda (name) (if (file-directory? (in-folder path name)) (string-append name "/") name))
                (sort string<? (directory-list path)))])
      (done (if (null? names) "It is empty." (shown names (count call "limit" 500) "names")))))

  (define reads-a-path '(reads-only (touches (action . read) (paths "path"))))

  (define (schema required . properties)
    (list '("type" . "object")
      (cons "properties" (map (lambda (p) (list (car p) (cons "type" (cadr p)) (cons "description" (caddr p)))) properties))
      (cons "required" (list->vector required))))
  (define path-property '("path" "string" "Where, absolute, from ~, or from the session's folder, which it is without one"))
  (define limit-property '("limit" "integer" "The most to show"))

  (define grep-tool
    (make-agent-tool "grep" "Finds lines in files by a regular expression, and gives each with its file and number."
      (schema '("pattern") '("pattern" "string" "An extended regular expression, as for grep -E") path-property
        '("glob" "string" "Only files like this, such as *.ts, or src/**/*.ts")
        '("ignore-case" "boolean" "Whether capitals do not matter") '("literal" "boolean" "Whether the pattern is plain text")
        '("context" "integer" "How many lines to show around each") limit-property)
      grep #f #f reads-a-path))
  (define find-tool
    (make-agent-tool "find" "Finds files by their names."
      (schema '("pattern")
        '("pattern" "string" "What the name is like, where * is any text: *.ts. With a slash it is about the whole path: src/*.ts") path-property limit-property)
      find-files #f #f reads-a-path))
  (define ls-tool
    (make-agent-tool "ls" "Lists what is in a folder." (schema '() path-property limit-property) list-folder #f #f reads-a-path)))
