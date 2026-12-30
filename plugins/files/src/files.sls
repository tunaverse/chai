#!chai
(plugin files)
(import (chai) (sessions) (sessions places) (tools) (host) (digest) (only (ai image) image-problem))

(define %most-lines 2000)
(define %most-bytes (* 50 1024))
(define %most-file (* 32 1024 1024))

(define (%path call)
  (let ([path (tools:argument call "path")] [home (or (getenv "HOME") "/")])
    (cond
      [(string=? path "") (errorf #f "path is empty")]
      [(char=? (string-ref path 0) #\/) path]
      [(or (string=? path "~") (and (> (string-length path) 1) (string=? (substring path 0 2) "~/")))
       (string-append home (substring path 1 (string-length path)))]
      [else (string-append (sessions:about (tools:call-session call) "folder") "/" path)])))

(define (%bytes path)
  (cond
    [(not (file-exists? path)) (errorf #f "there is no file ~a" path)]
    [(file-directory? path) (errorf #f "~a is a folder" path)]
    [else
     (let ([in (or (host-open-regular-file path) (errorf #f "~a is not a regular file" path))])
       (call-with-port in
         (lambda (in)
           (when (> (port-length in) %most-file) (errorf #f "~a is larger than 32 MB; use bash" path))
           (let ([bytes (get-bytevector-all in)]) (if (eof-object? bytes) (make-bytevector 0) bytes)))))]))

(define (%hash bytes) (format "~(~64,'0x~)" (bytevector-uint-ref (digest sha256 bytes) 0 'big 32)))

;; Those of the user, whose mode is as he has it.
(define (%make-folders! path)
  (unless (or (string=? path "") (file-directory? path))
    (%make-folders! (path-parent path))
    (guard (c [(file-directory? path) (void)]) (mkdir path))))
(define (%folder-of path) (let ([above (path-parent path)]) (if (string=? above "") "." above)))

;; In one step, so that a Chai that ends meanwhile leaves none that is half written.
(define (%write-small! path text)
  (%make-folders! (path-parent path))
  (let ([new (format "~a.~a.~a" path (get-process-id) (get-thread-id))])
    (call-with-output-file new (lambda (out) (put-string out text)) 'replace)
    (rename-file new path)))
(define (%read-small path)
  (and (file-exists? path) (let ([text (call-with-input-file path get-string-all)]) (if (eof-object? text) "" text))))

;; What each file was when the session last read or wrote it, so that a change made meanwhile by another is not undone.
(define (%seen-file call path)
  (format "~a/seen/~a/~a" sessions:folder (sessions:id (tools:call-session call)) (%hash (string->utf8 path))))
(define (%seen! call path bytes) (%write-small! (%seen-file call path) (%hash bytes)))
(define (%check-seen call path bytes)
  (let ([seen (%read-small (%seen-file call path))])
    (when (and seen (not (string=? seen (%hash bytes))))
      (errorf #f "~a has changed since you read it. Read it again, then make the change." path))))

;;; Reading

(define (%image-type bytes)
  (define (starts? at . expected)
    (and (<= (+ at (length expected)) (bytevector-length bytes))
         (let loop ([at at] [expected expected])
           (or (null? expected) (and (= (bytevector-u8-ref bytes at) (car expected)) (loop (+ at 1) (cdr expected)))))))
  (cond
    [(starts? 0 #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A) "image/png"]
    [(starts? 0 #xFF #xD8 #xFF) "image/jpeg"]
    [(starts? 0 #x47 #x49 #x46 #x38) "image/gif"]
    [(and (starts? 0 #x52 #x49 #x46 #x46) (starts? 8 #x57 #x45 #x42 #x50)) "image/webp"]
    [else #f]))

(define (%lines bytes)
  (call-with-port (open-bytevector-input-port bytes (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace)))
    (lambda (in)
      (let loop ([found '()])
        (let ([line (get-line in)])
          (if (eof-object? line) (list->vector (reverse found)) (loop (cons line found))))))))

(define (%size text) (bytevector-length (string->utf8 text)))

;; The lines from FROM on, counted from 0, until MOST lines or bytes, joined, and the number of the line after the last.
(define (%shown lines from most)
  (let loop ([i from] [bytes 0] [taken '()])
    (if (or (= i (vector-length lines)) (= (- i from) most) (> (+ bytes (%size (vector-ref lines i))) %most-bytes))
        (values (apply string-append (map (lambda (line) (string-append line "\n")) (reverse taken))) i)
        (loop (+ i 1) (+ bytes (%size (vector-ref lines i)) 1) (cons (vector-ref lines i) taken)))))

(define (%read-text path bytes offset limit)
  (let* ([lines (%lines bytes)] [total (vector-length lines)] [from (max 0 (- offset 1))])
    (cond
      [(= total 0) ""]
      [(>= from total) (tools:failed (format "Offset ~a is beyond end of file (~a lines total)" offset total))]
      [else
       (let-values ([(text end) (%shown lines from (if limit (min limit %most-lines) %most-lines))])
         (cond
           [(= end from)
            (format "[Line ~a is ~a bytes, exceeds ~a byte limit. Use bash: sed -n '~ap' ~a | head -c ~a]" (+ from 1)
              (%size (vector-ref lines from)) %most-bytes (+ from 1) path %most-bytes)]
           [(= end total) text]
           [(and limit (= (- end from) limit))
            (format "~a\n[~a more lines in file. Use offset=~a to continue.]" text (- total end) (+ end 1))]
           [else
            (format "~a\n[Showing lines ~a-~a of ~a. Use offset=~a to continue.]" text (+ from 1) end total (+ end 1))]))])))

(define (%read call)
  (let* ([path (%path call)] [bytes (%bytes path)] [type (%image-type bytes)]
         [offset (tools:argument call "offset" 1)] [limit (tools:argument call "limit")])
    (cond
      [type
       (let ([problem (image-problem type bytes)] [note (format "Read image file ~a [~a]" path type)])
         (if problem
             (string-append note "\n" problem)
             (tools:make-outcome "done" note (list `(("type" . ,type) ("data" . ,bytes))))))]
      [else
       (when (or (< offset 1) (and limit (< limit 1))) (errorf #f "offset and limit are 1 or more"))
       (%seen! call path bytes)
       (%read-text path bytes offset limit)])))

;;; Changing

;; One change at a time, so that two calls on one file do not undo each other.
(define %changing (make-mutex))

(define (%intent call)
  (format "~a/calls/~a/~a/intent" sessions:folder (sessions:id (tools:call-session call)) (tools:call-id call)))

;; The temporary file of a change under way is noted here, so that one that Chai ended in the middle of is removed.
(define %temporaries (string-append sessions:folder "/temporaries"))
(define (%temporary? path)
  (let ([name (path-last path)])
    (let look ([i 0])
      (and (<= (+ i 6) (string-length name))
           (or (string=? (substring name i (+ i 6)) ".chai-") (look (+ i 1)))))))
(define (%remove-temporaries!)
  (when (file-directory? %temporaries)
    (for-each
      (lambda (name)
        (let* ([note (string-append %temporaries "/" name)] [path (%read-small note)])
          ;; A note cut short by a loss of power names another file, which is not Chai's to remove.
          (when (and path (%temporary? path) (file-exists? path)) (delete-file path))
          (delete-file note)))
      (directory-list %temporaries))))

(define (%contents port)
  (set-port-position! port 0)
  (let ([bytes (get-bytevector-all port)]) (if (eof-object? bytes) (make-bytevector 0) bytes)))
(define (%read-whole path) (and (file-exists? path) (call-with-port (open-file-input-port path) %contents)))

;; Puts BYTES in a new file beside REAL, on the disk, and calls LAST with its name, which is to move it or remove it.
(define (%make-beside call real bytes last)
  (let ([temporary (format "~a.chai-~a-~a" real (get-process-id) (tools:call-id call))]
        [note (format "~a/~a-~a" %temporaries (sessions:id (tools:call-session call)) (tools:call-id call))])
    (make-folders! %temporaries)
    (%write-small! note temporary)
    (sync! note)
    (sync! %temporaries)
    (let ([port (or (host-open-new-file temporary #o666 (buffer-mode none))
                    (begin (delete-file temporary) (host-open-new-file temporary #o666 (buffer-mode none))))])
      (dynamic-wind
        void
        (lambda ()
          (put-bytevector port bytes)
          (host-sync-file! (port-file-descriptor port)))
        (lambda () (close-port port))))
    (when (file-exists? real) (chmod temporary (get-mode real)))
    (dynamic-wind
      void
      (lambda () (last temporary))
      (lambda () (delete-file temporary) (delete-file note)))))

;; A whole new file takes the old one's place, so that it is never read half written. BEFORE is what the file held that
;; the change was made from, or #f when there was none: what someone else saves meanwhile wins. What the file is to hold
;; is noted first, so that a Chai that finds this call unsettled can tell whether it was done.
(define (%replace! call path bytes before)
  (define real (if (file-exists? path) (host-real-path path) path))
  (define (changed!)
    (errorf #f "~a was changed while this was made, and is left as it was saved. Read it again, then make the change."
      path))
  (when (and (file-symbolic-link? path) (not (file-exists? path)))
    (errorf #f "~a is a link to a file that is not there, so nothing was written. Write the file that it names, or remove \
                the link with bash." path))
  ;; Also one with no write bit at all, which the system would let root write.
  (when (and (file-exists? real) (or (zero? (fxand (get-mode real) #o222)) (not (writable? real))))
    (errorf #f "~a is read-only, so nothing was written. Change its mode with bash only if the user wants it changed."
      path))
  (%make-folders! (path-parent real))
  (%make-beside call real bytes
    (lambda (temporary)
      ;; The note is on the disk before the file changes, and the change before the record says that the call is done.
      (make-folders! (path-parent (%intent call)))
      (%write-small! (%intent call) (string-append (%hash bytes) " " real))
      (sync! (%intent call))
      (sync! (path-parent (%intent call)))
      ;; Looked at as late as can be. The file is held open, as an editor can write into it rather than replace it.
      (let ([old (and before (file-exists? real) (open-file-input-port real (file-options) (buffer-mode none)))])
        (dynamic-wind
          void
          (lambda ()
            (unless (if before (and old (bytevector=? (%contents old) before)) (not (file-exists? real))) (changed!))
            (rename-file temporary real)
            (when old
              ;; A moment for an editor that had the file open to write what it was about to.
              (sleep (make-time 'time-duration 20000000 0))
              (let ([now (%contents old)])
                (unless (bytevector=? now before)
                  ;; Written into the old file between the look and the rename: that goes back in its place, unless it
                  ;; has been saved there again meanwhile.
                  (when (equal? (%read-whole real) bytes)
                    (%make-beside call real now (lambda (again) (rename-file again real))))
                  (changed!)))))
          (lambda () (when old (close-port old)))))
      (sync! (%folder-of real))))
  (%seen! call path bytes))

(define (%write call)
  (let ([path (%path call)] [bytes (string->utf8 (tools:argument call "content"))])
    (with-mutex %changing
      (let ([before (and (file-exists? path) (%bytes path))])
        (when before (%check-seen call path before))
        (%replace! call path bytes before)))
    (format "Successfully wrote to ~a" path)))

(define (%find text part from)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i from])
      (cond
        [(> (+ i m) n) #f]
        [(let same? ([j 0]) (or (= j m) (and (char=? (string-ref text (+ i j)) (string-ref part j)) (same? (+ j 1))))) i]
        [else (loop (+ i 1))]))))

(define (%count text part)
  (let loop ([from 0] [count 0])
    (let ([at (%find text part from)]) (if at (loop (+ at 1) (+ count 1)) count))))

;; Where each of the edits is in TEXT, as (start end new) in the order of the text.
(define (%places path text edits)
  (define places
    (map (lambda (edit i)
           (let* ([old (cdr (assoc "oldText" edit))] [new (cdr (assoc "newText" edit))] [count (%count text old)])
             (cond
               [(string=? old "") (errorf #f "edits[~a].oldText must not be empty in ~a." i path)]
               [(= count 0)
                (errorf #f "Could not find edits[~a] in ~a. The oldText must match exactly including all whitespace and \
                            newlines." i path)]
               [(> count 1)
                (errorf #f "Found ~a occurrences of edits[~a] in ~a. Each oldText must be unique. Please provide more context \
                            to make it unique." count i path)]
               [else (let ([at (%find text old 0)]) (list at (+ at (string-length old)) new i))])))
      edits (iota (length edits))))
  (let ([sorted (list-sort (lambda (a b) (< (car a) (car b))) places)])
    (let loop ([rest sorted])
      (when (and (pair? rest) (pair? (cdr rest)))
        (when (> (cadr (car rest)) (car (cadr rest)))
          (errorf #f "edits[~a] and edits[~a] overlap in ~a. Merge them into one edit or target disjoint regions."
            (cadddr (car rest)) (cadddr (cadr rest)) path))
        (loop (cdr rest))))
    sorted))

(define (%applied text places)
  (let loop ([places places] [from 0] [made '()])
    (if (null? places)
        (apply string-append (reverse (cons (substring text from (string-length text)) made)))
        (let ([place (car places)])
          (loop (cdr places) (cadr place) (cons* (caddr place) (substring text from (car place)) made))))))

(define (%replace-all text old new)
  (let loop ([from 0] [made '()])
    (let ([at (%find text old from)])
      (if at
          (loop (+ at (string-length old)) (cons* new (substring text from at) made))
          (apply string-append (reverse (cons (substring text from (string-length text)) made)))))))

(define (%edit call)
  (define path (%path call))
  (define edits (vector->list (tools:argument call "edits")))
  (unless (and (pair? edits)
               (for-all (lambda (e) (and (list? e) (assoc "oldText" e) (assoc "newText" e) (string? (cdr (assoc "oldText" e)))
                                         (string? (cdr (assoc "newText" e)))))
                 edits))
    (errorf #f "edits must have at least one replacement, each with oldText and newText"))
  (with-mutex %changing
    (let* ([bytes (%bytes path)] [text (utf8->string bytes)])
      (%check-seen call path bytes)
      ;; Text that is not UTF-8 would be written back changed where nobody asked.
      (unless (bytevector=? (string->utf8 text) bytes) (errorf #f "~a is not UTF-8 text; use bash to change it" path))
      ;; Where every line ends in a return and a newline, the model writes newlines alone.
      (let* ([returns? (and (%find text "\r\n" 0) (= (%count text "\n") (%count text "\r\n")))]
             [plain (if returns? (%replace-all text "\r\n" "\n") text)]
             [made (%applied plain (%places path plain edits))])
        (when (string=? made plain) (errorf #f "No changes made to ~a. The replacements produced identical content." path))
        (%replace! call path (string->utf8 (if returns? (%replace-all made "\n" "\r\n") made)) bytes))))
  (format "Successfully replaced ~a block(s) in ~a." (length edits) path))

;; A call that had noted what the file was to hold was done if it holds that; one that had not, changed nothing.
(define (%settle run)
  (lambda (call)
    ;; One cut short says nothing, and then nothing was changed either.
    (let ([intent (%read-small (%intent call))])
      (if (and intent (> (string-length intent) 65))
          (let ([hash (substring intent 0 64)] [path (substring intent 65 (string-length intent))])
            (if (and (file-exists? path) (string=? (%hash (%bytes path)) hash))
                (format "~a is written." path)
                (tools:failed (format "Chai stopped while it changed ~a, which is not as it was to be. Read it before going on."
                                path))))
          (run call)))))

(define (%edit-parameters)
  `(("type" . "array")
    ("items" . (("type" . "object")
                ("properties"
                 . (("oldText" . (("type" . "string")
                                  ("description" . "Exact text for one targeted replacement. It must be unique in the original \
                                                    file and must not overlap with any other edits[].oldText in the same call.")))
                    ("newText" . (("type" . "string") ("description" . "Replacement text for this targeted edit.")))))
                ("required" . #("oldText" "newText"))))))

(%remove-temporaries!)

(tools:add! "read"
  "Read the contents of a file. Supports text files and images (jpg, png, gif, webp). Images are sent as attachments. For \
   text files, output is truncated to 2000 lines or 50KB (whichever is hit first). Use offset/limit for large files. When \
   you need the full file, continue with offset until complete."
  '(("path" "string" "Path to the file to read (relative or absolute)")
    ("offset" "integer" "Line number to start reading from (1-indexed)" optional)
    ("limit" "integer" "Maximum number of lines to read" optional))
  %read %read #f)
(tools:add! "write"
  "Write content to a file. Creates the file if it doesn't exist, overwrites if it does. Automatically creates parent \
   directories. Use write only for new files or complete rewrites."
  '(("path" "string" "Path to the file to write (relative or absolute)") ("content" "string" "Content to write to the file"))
  %write (%settle %write) #f)
(tools:add! "edit"
  "Edit a single file using exact text replacement. Every edits[].oldText must match a unique, non-overlapping region of the \
   original file. If two changes affect the same block or nearby lines, merge them into one edit instead of emitting \
   overlapping edits. Do not include large unchanged regions just to connect distant changes."
  `(("path" "string" "Path to the file to edit (relative or absolute)")
    ("edits" ,(%edit-parameters) "One or more targeted replacements. Each edit is matched against the original file, not \
                                  incrementally."))
  %edit (%settle %edit) #f)
