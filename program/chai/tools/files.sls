;;; Tools that read and change text files. A change is worked out from the
;;; file's bytes, saved as an intent with their hashes, and made by putting a
;;; whole new file in the old one's place; the hashes then tell an engine that
;;; comes after a crash how far it got.
(library (chai tools files)
  (export read-tool write-tool edit-tool)
  (import (chezscheme) (digest) (host) (chai plugin))

  ;; As the session's commands would find it.
  (define (home call)
    (cond
      [(assoc "HOME" (call-environment call)) => cdr]
      [else (or (host-user-home) (error 'path "you have no home folder"))]))

  ;; Chez's path-absolute? is true of "~/x", which nothing below it expands.
  (define (absolute call path)
    (define n (string-length path))
    (cond
      [(char=? (string-ref path 0) #\/) path]
      [(and (char=? (string-ref path 0) #\~) (or (= n 1) (char=? (string-ref path 1) #\/)))
       (string-append (home call) (substring path 1 n))]
      [else (string-append (call-folder call) "/" path)]))

  (define (given-path call)
    (let ([path (call-argument call "path")])
      (unless (and (string? path) (not (string=? path ""))) (error 'path "path must be a string"))
      (absolute call path)))

  ;; The file itself, behind any links, or where it would be made. Two names
  ;; of one file must give one lock.
  (define (target path)
    (or (host-real-path path)
        (if (file-symbolic-link? path)
            (error 'path "this is a link to a file that is not there" path)
            (let ([folder (path-parent path)])
              (string-append
                (if (string=? folder "/") "" (target folder))
                "/" (path-last path))))))

  (define (strip-slashes path)
    (let loop ([end (string-length path)])
      (if (and (> end 1) (char=? (string-ref path (- end 1)) #\/))
          (loop (- end 1))
          (substring path 0 end))))

  ;; #f when there is none.
  (define (open-file path)
    (and (file-exists? path)
         (or (host-open-regular-file path)
             (error 'path (if (file-directory? path) "this is a folder" "this is not a regular file")
               path))))

  ;; A change takes some twenty times the memory of the file.
  (define most-changed (* 8 1024 1024))

  (define (file-bytes path)
    (let ([in (open-file path)])
      (and in
           (call-with-port in
             (lambda (in)
               (when (> (port-length in) most-changed)
                 (error 'path "this file is larger than 8 MB, so only bash can change it" path))
               (let ([bytes (get-bytevector-all in)]) (if (eof-object? bytes) (bytevector) bytes)))))))

  (define (hash bytes)
    (if bytes (format "~(~64,'0x~)" (bytevector-uint-ref (digest sha256 bytes) 0 'big 32)) "absent"))

  (define mark '#vu8(#xEF #xBB #xBF))

  (define (marked? bytes)
    (and (fx>= (bytevector-length bytes) 3)
         (fx= (bytevector-u8-ref bytes 0) #xEF) (fx= (bytevector-u8-ref bytes 1) #xBB)
         (fx= (bytevector-u8-ref bytes 2) #xBF)))

  (define (joined a b)
    (let ([whole (make-bytevector (+ (bytevector-length a) (bytevector-length b)))])
      (bytevector-copy! a 0 whole 0 (bytevector-length a))
      (bytevector-copy! b 0 whole (bytevector-length a) (bytevector-length b))
      whole))

  (define (without-mark bytes)
    (if (marked? bytes)
        (let ([rest (make-bytevector (- (bytevector-length bytes) 3))])
          (bytevector-copy! bytes 3 rest 0 (bytevector-length rest))
          rest)
        bytes))

  ;; Without its byte-order mark. What is no UTF-8 would be read as other
  ;; characters, and written back as those.
  (define (text-of path bytes)
    (let* ([rest (without-mark bytes)] [text (utf8->string rest)])
      (unless (bytevector=? rest (string->utf8 text))
        (error 'path "this file is not UTF-8 text, so changing it here would damage it" path))
      text))

  (define (with-mark-of before text)
    (let ([bytes (string->utf8 text)])
      (if (and before (marked? before) (not (marked? bytes))) (joined mark bytes) bytes)))

  (define (at? text i c) (and (fx< i (string-length text)) (char=? (string-ref text i) c)))

  ;; Without the returns that stand before a newline, and a vector of where
  ;; each character was, with the end after them.
  (define (with-plain-lines text)
    (let* ([n (string-length text)] [plain (make-string n)] [places (make-fxvector (fx+ n 1))])
      (let loop ([i 0] [to 0])
        (cond
          [(fx= i n)
           (fxvector-set! places to n)
           (values (string-truncate! plain to) places)]
          [(and (char=? (string-ref text i) #\return) (at? text (fx+ i 1) #\newline))
           (string-set! plain to #\newline)
           (fxvector-set! places to i)
           (loop (fx+ i 2) (fx+ to 1))]
          [else
           (string-set! plain to (string-ref text i))
           (fxvector-set! places to i)
           (loop (fx+ i 1) (fx+ to 1))]))))
  (define (plain-lines text) (let-values ([(plain places) (with-plain-lines text)]) plain))

  (define (with-returns text)
    (call-with-string-output-port
      (lambda (out)
        (string-for-each
          (lambda (c)
            (when (char=? c #\newline) (put-char out #\return))
            (put-char out c))
          (plain-lines text)))))

  (define (find-from text part from)
    (let ([last (fx- (string-length text) (string-length part))] [m (string-length part)])
      (let loop ([i from])
        (cond
          [(fx> i last) #f]
          [(let same? ([j 0])
             (or (fx= j m)
                 (and (char=? (string-ref text (fx+ i j)) (string-ref part j)) (same? (fx+ j 1)))))
           i]
          [else (loop (fx+ i 1))]))))

  (define (count-of text part)
    (let loop ([from 0] [count 0])
      (let ([at (find-from text part from)]) (if at (loop (fx+ at 1) (+ count 1)) count))))

  ;; Whether the first newline at or after FROM and before TO has a return
  ;; before it, or none when there is no newline.
  (define (line-ending text from to)
    (let ([at (find-from text "\n" from)])
      (cond
        [(or (not at) (fx>= at to)) 'none]
        [(and (fx> at 0) (char=? (string-ref text (fx- at 1)) #\return)) 'return]
        [else 'plain])))

  ;; Only what is replaced changes: a file can have lines of both kinds.
  (define (replaced path text old new)
    (let-values ([(plain places) (with-plain-lines text)] [(old) (plain-lines old)])
      (let ([at (find-from plain old 0)])
        (cond
          [(not at) (error 'edit "old is not in the file" path)]
          [(find-from plain old (fx+ at 1))
           (error 'edit
             (format "old is in the file ~a times; give more of what is around it" (count-of plain old))
             path)]
          [else
           (let* ([start (fxvector-ref places at)]
                  [end (fxvector-ref places (fx+ at (string-length old)))]
                  [inside (line-ending text start end)]
                  [ending (if (eq? inside 'none) (line-ending text 0 (string-length text)) inside)])
             (values
               (string-append (substring text 0 start)
                 (if (eq? ending 'return) (with-returns new) new)
                 (substring text end (string-length text)))
               (+ 1 (count-of (substring plain 0 at) "\n"))))]))))

  (define (only-returns? text)
    (let ([lines (count-of text "\n")]) (and (> lines 0) (= lines (count-of text "\r\n")))))

  (define (file-stat path)
    (let ([bytes (make-immobile-bytevector (ftype-sizeof stat))])
      (unless (fx= 0 (c-lstat path (object->reference-address bytes)))
        (error 'path "cannot look at the file" path))
      (let ([s (make-ftype-pointer stat (object->reference-address bytes))])
        (let ([facts (list (ftype-ref stat (links) s) (ftype-ref stat (uid) s) (ftype-ref stat (gid) s))])
          (keep-live bytes)
          facts))))
  (define c-lstat
    (begin
      (load-shared-object #f)
      (foreign-procedure lstat-entry (string uptr) int)))
  (define c-chown (foreign-procedure "chown" (string unsigned-32 unsigned-32) int))
  (define c-access (foreign-procedure "access" (string int) int))
  (define may-write 2)
  (define (writable? path) (fx= 0 (c-access path may-write)))
  (define c-open (foreign-procedure (__varargs_after 2) "open" (string int) int))
  (define c-close (foreign-procedure "close" (int) int))

  (define (sync-port! port)
    (let ([errno (host-sync-file! (port-file-descriptor port))])
      (unless (eqv? errno 0) (error 'write (host-error-message errno) (port-name port)))))
  ;; Some file systems cannot, and the file is whole either way.
  (define (sync-folder-of! path)
    (let ([fd (c-open (path-parent path) 0)])
      (when (fx>= fd 0)
        (host-sync-file! fd)
        (c-close fd))))

  (define (delete-if-there! path) (when (file-exists? path) (delete-file path)))

  (define (write-new! path bytes mode)
    (let ([port (or (host-open-new-file path mode (buffer-mode none))
                    (error 'write "a file of this name has come meanwhile" path))])
      (dynamic-wind
        void
        (lambda ()
          (put-bytevector port bytes)
          (sync-port! port))
        (lambda () (close-port port)))))

  (define (free-name path)
    (let loop ([n 1])
      (let ([name (format "~a/.~a.~a.new" (path-parent path) (path-last path) n)])
        (if (or (file-exists? name) (file-symbolic-link? name)) (loop (+ n 1)) name))))

  ;; False when the new file cannot have the old one's owner.
  (define (take-owner! temporary stat)
    (or (equal? (cdr (file-stat temporary)) (cdr stat))
        (fx= 0 (c-chown temporary (cadr stat) (caddr stat)))))

  ;; Written over in its place, as another file there would not be the one
  ;; that its other names, or its owner, know. Nothing is cut off before the
  ;; end, so that a crash leaves the beginning of the new and the rest of the
  ;; old.
  (define (write-over! path bytes)
    (let ([port (open-file-output-port path (file-options no-create no-fail no-truncate) (buffer-mode none))])
      (dynamic-wind
        void
        (lambda ()
          (put-bytevector port bytes)
          (truncate-port port (bytevector-length bytes))
          (sync-port! port))
        (lambda () (close-port port)))))

  (define (kept call name) (string-append (call-work-folder call) "/" name))

  (define (make-parents! path)
    (let ([folder (path-parent path)])
      (unless (file-directory? folder)
        (make-parents! folder)
        (guard (c [(file-directory? folder) (void)]) (mkdir folder)))))

  (define (written path details)
    (done (format "~a is written." path) (cons (cons "path" path) details)))

  ;; COMPUTE takes the path and the file's bytes, or #f when there is none,
  ;; and gives those it is to have, and details for clients.
  (define (change! call compute)
    (define path (target (strip-slashes (given-path call))))
    (call-lock! call path)
    (let*-values ([(before) (file-bytes path)] [(after details) (compute path before)])
      (cond
        [(equal? before after) (done (format "~a has this content already." path))]
        [(> (bytevector-length after) most-changed)
         (failed (format "~a would be larger than 8 MB, so only bash can change it so." path))]
        ;; A new file in its place needs only the folder's permission.
        [(and before (not (writable? path))) (failed (format "~a may not be written by you." path))]
        [else
         (let* ([stat (and before (file-stat path))] [temporary (free-name path)]
                [over? (and stat (> (car stat) 1))])
           (define (intend-over!)
             (delete-if-there! (kept call "before"))
             (delete-if-there! (kept call "after"))
             (write-new! (kept call "before") before #o600)
             (write-new! (kept call "after") after #o600)
             (intend! call (data (cons "over" #t))))
           (define (data how)
             (list (cons "path" path) (cons "before" (hash before)) (cons "after" (hash after))
               (cons "details" details) how))
           (define (changed-meanwhile?) (not (equal? (hash (file-bytes path)) (hash before))))
           (define (refuse-changed)
             (failed (format "~a was changed by something else just now. Read it again." path)))
           (define (replace!)
             (intend! call (data (cons "temporary" temporary)))
             (make-parents! path)
             (write-new! temporary after (if before #o600 #o666))
             (cond
               [(and before (not (take-owner! temporary stat)))
                (delete-file temporary)
                (overwrite!)]
               [else
                (when before (chmod temporary (get-mode path)))
                (cond
                  [(changed-meanwhile?) (delete-file temporary) (refuse-changed)]
                  [else
                   (rename-file temporary path)
                   (sync-folder-of! path)
                   (written path details)])]))
           (define (overwrite!)
             (intend-over!)
             (cond
               [(changed-meanwhile?) (refuse-changed)]
               [else (write-over! path after) (written path details)]))
           (if over? (overwrite!) (replace!)))])))

  ;; Whether NOW is the beginning of AFTER and then the rest of BEFORE.
  (define (partly-written? now before after)
    (define (byte bytes i) (and (fx< i (bytevector-length bytes)) (bytevector-u8-ref bytes i)))
    (define n (bytevector-length now))
    (let ([shared
           (let loop ([i 0])
             (if (and (fx< i n) (eqv? (byte now i) (byte after i))) (loop (fx+ i 1)) i))])
      (let loop ([i shared])
        (or (fx>= i n) (and (eqv? (byte now i) (byte before i)) (loop (fx+ i 1)))))))

  (define (settle call data)
    (define (get name) (cond [(assoc name data) => cdr] [else #f]))
    (define path (get "path"))
    (define now (file-bytes path))
    (define (is? name) (string=? (hash now) (get name)))
    (define (half-way?)
      (and (get "over") now (file-exists? (kept call "before")) (file-exists? (kept call "after"))
           (partly-written? now (file-bytes (kept call "before")) (file-bytes (kept call "after")))))
    (when (get "temporary") (delete-if-there! (get "temporary")))
    (cond
      [(is? "after") (written path (get "details"))]
      [(is? "before") 'not-started]
      [(half-way?)
       (write-over! path (file-bytes (kept call "after")))
       (written path (get "details"))]
      [else
       (unknown
         (format "Chai stopped while it changed ~a, and the file is now neither as it was nor as it was to be."
           path))]))

  (define (write-file call)
    (let ([content (call-argument call "content")])
      (unless (string? content) (error 'write "content must be a string"))
      (change! call
        (lambda (path before)
          (let ([old (and before (text-of path before))])
            (values
              (with-mark-of before
                (if (and old (only-returns? old)) (with-returns content) content))
              (list (cons "created" (not before)))))))))

  (define (edit-file call)
    (let ([old (call-argument call "old")] [new (call-argument call "new")])
      (unless (and (string? old) (string? new)) (error 'edit "old and new must be strings"))
      (when (string=? old "") (error 'edit "old must not be empty"))
      (change! call
        (lambda (path before)
          (unless before (error 'edit "there is no such file" path))
          (let-values ([(text line) (replaced path (text-of path before) old new)])
            (values (with-mark-of before text) (list (cons "line" line))))))))

  (define most-lines 2000)
  ;; Less than what cuts the middle out of a result.
  (define most-characters 36000)

  (define (whole-number name value default)
    (cond
      [(not value) default]
      [(and (fixnum? value) (fx> value 0)) value]
      [else (error 'read (string-append name " must be a whole number above 0"))]))

  ;; Enough for more than most-characters, however long each is. The last one
  ;; may be cut, but is then not among those shown.
  (define most-bytes (+ (bytevector-length mark) (* 4 (+ most-characters 2))))

  (define (too-few-lines count path) (error 'read (format "the file has only ~a lines" count) path))

  ;; The place of the first byte of line FROM, or the file's end when it only
  ;; ends the line before.
  (define (line-place call in from path)
    (define chunk (make-bytevector 65536))
    (let next-chunk ([line 1] [at 0] [ended? #t])
      (define n (if (= line from) 0 (get-bytevector-n! in chunk 0 (bytevector-length chunk))))
      (cond
        [(= line from) at]
        [(eof-object? n) (too-few-lines (if ended? (- line 1) line) path)]
        [(call-cancelled? call) (error 'read "it was stopped" path)]
        [else
         (let loop ([i 0] [line line])
           (cond
             [(= line from) (+ at i)]
             [(fx= i n) (next-chunk line (+ at n) (fx= (bytevector-u8-ref chunk (fx- n 1)) 10))]
             [else (loop (fx+ i 1) (if (fx= (bytevector-u8-ref chunk i) 10) (+ line 1) line))]))])))

  ;; The beginning of what FROM and the lines after it hold.
  (define (bytes-from call path from)
    (call-with-port (or (open-file path) (error 'read "there is no such file" path))
      (lambda (in)
        (let ([place (line-place call in from path)])
          (set-port-position! in place)
          (let ([bytes (get-bytevector-n in most-bytes)])
            (cond
              [(not (eof-object? bytes)) (if (= place 0) (without-mark bytes) bytes)]
              [(= from 1) (bytevector)]
              [else (too-few-lines (- from 1) path)]))))))

  (define (begins-with? bytes part)
    (let ([n (bytevector-length part)])
      (and (fx<= n (bytevector-length bytes))
           (let loop ([i 0])
             (or (fx= i n)
                 (and (fx= (bytevector-u8-ref bytes i) (bytevector-u8-ref part i)) (loop (fx+ i 1))))))))

  (define (read-file call)
    (define path (given-path call))
    (define from (whole-number "from" (call-argument call "from") 1))
    (define limit (whole-number "lines" (call-argument call "lines") most-lines))
    (define bytes (bytes-from call path from))
    (define text
      (bytevector->string bytes
        (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace))))
    (define n (string-length text))
    (define (line-after i) (let ([at (find-from text "\n" i)]) (if at (fx+ at 1) n)))
    (define (shown end more)
      (let ([part (substring text 0 end)])
        (done
          (string-append part more
            (if (begins-with? bytes (string->utf8 part))
                ""
                "\n[This file is not UTF-8 text; what could not be read is shown as \xFFFD;.]")))))
    (let loop ([end 0] [lines 0])
      (let ([next (line-after end)])
        (cond
          [(fx= end n) (shown end "")]
          [(and (= lines 0) (> next most-characters))
           (shown most-characters
             (format "\n[Line ~a goes on. Use bash to see the rest of it. Read on with from = ~a.]" from
               (+ from 1)))]
          [(or (= lines limit) (> next most-characters))
           (shown end (format "[There is more. Read on with from = ~a.]" (+ from lines)))]
          [else (loop next (+ lines 1))]))))

  (define (schema required . properties)
    (list '("type" . "object")
      (cons "properties"
        (map (lambda (p) (list (car p) (cons "type" (cadr p)) (cons "description" (caddr p)))) properties))
      (cons "required" (list->vector required))))

  (define path-property '("path" "string" "The file, absolute, from ~, or from the session's folder"))

  (define read-tool
    (make-agent-tool "read" "Reads a text file, up to 2000 lines at a time."
      (schema '("path") path-property '("from" "integer" "The number of the first line, from 1")
        '("lines" "integer" "How many lines"))
      read-file #f #f '(reads-only)))
  (define write-tool
    (make-agent-tool "write" "Writes a whole text file, and the folders it is in. To change a part of one, use edit."
      (schema '("path" "content") path-property '("content" "string" "All of the file"))
      write-file settle))
  (define edit-tool
    (make-agent-tool "edit" "Replaces text that is in a file exactly once."
      (schema '("path" "old" "new") path-property
        '("old" "string" "The text there now, with enough around it to be found only once")
        '("new" "string" "The text to put in its place"))
      edit-file settle)))
