(library (sessions places)
  (export data-folder config-folder full-path socket-path log-path make-folders! sync! flock! make-link writable?)
  (import (chezscheme))

  (define (variable name)
    (let ([value (getenv name)]) (and value (not (string=? value "")) value)))

  (define (data-folder)
    (string-append
      (or (variable "XDG_DATA_HOME")
          (string-append (or (variable "HOME") (errorf #f "HOME is not set")) "/.local/share"))
      "/chai"))

  (define (config-folder)
    (string-append (or (variable "XDG_CONFIG_HOME") (string-append (or (variable "HOME") "") "/.config")) "/chai"))

  (define (starts? text start)
    (let ([n (string-length start)]) (and (>= (string-length text) n) (string=? (substring text 0 n) start))))

  ;; The names in TEXT, without . and .. and what .. takes back.
  (define (names text)
    (let loop ([i 0] [from 0] [found '()])
      (define (with-this)
        (let ([name (substring text from i)])
          (cond
            [(member name '("" ".")) found]
            [(string=? name "..") (if (null? found) '() (cdr found))]
            [else (cons name found)])))
      (cond
        [(= i (string-length text)) (reverse (with-this))]
        [(char=? (string-ref text i) #\/) (loop (+ i 1) (+ i 1) (with-this))]
        [else (loop (+ i 1) from found)])))

  (define (full-path path base)
    "PATH as an absolute path without . and .., from the home folder when it begins with ~, and else from the absolute
folder BASE when it is relative."
    (let ([found (names (cond
                          [(starts? path "/") path]
                          [(or (string=? path "~") (starts? path "~/"))
                           (string-append (or (variable "HOME") "") (substring path 1 (string-length path)))]
                          [else (string-append base "/" path)]))])
      (if (null? found) "/" (apply string-append (map (lambda (name) (string-append "/" name)) found)))))

  (define (socket-path) (string-append (data-folder) "/socket"))
  (define (log-path) (string-append (data-folder) "/log"))

  ;; Every call of the system that can wait is collect-safe, else each thread that wants memory waits for it too. Such a
  ;; call takes no Scheme string.
  (define loaded (load-shared-object #f))
  (define (call-with-c-string text use)
    (let* ([bytes (string->utf8 text)] [n (bytevector-length bytes)] [pointer (foreign-alloc (+ n 1))])
      (do ([i 0 (+ i 1)]) ((= i n)) (foreign-set! 'unsigned-8 pointer i (bytevector-u8-ref bytes i)))
      (foreign-set! 'unsigned-8 pointer n 0)
      (dynamic-wind void (lambda () (use pointer)) (lambda () (foreign-free pointer)))))

  (define c-open (foreign-procedure __collect_safe "open" (uptr int) int))
  (define c-close (foreign-procedure __collect_safe "close" (int) int))
  (define c-sync
    (if (memq (machine-type) '(a6osx ta6osx arm64osx tarm64osx))
        ;; fsync leaves the bytes in the disk's own memory there; this is F_FULLFSYNC.
        (let ([c-fcntl (foreign-procedure __collect_safe "fcntl" (int int) int)]) (lambda (fd) (c-fcntl fd 51)))
        (foreign-procedure __collect_safe "fsync" (int) int)))
  (define c-flock (foreign-procedure __collect_safe "flock" (int int) int))
  (define c-symlink (foreign-procedure __collect_safe "symlink" (uptr uptr) int))
  (define c-access (foreign-procedure __collect_safe "access" (uptr int) int))

  (define (flock! fd operation)
    "As flock does: 0 when done."
    (c-flock fd operation))

  (define (make-link target path)
    "Makes PATH a symbolic link to TARGET, and gives 0, unless there is something of that name."
    (call-with-c-string target (lambda (t) (call-with-c-string path (lambda (p) (c-symlink t p))))))

  (define (writable? path)
    "Whether this user may write the file PATH."
    (call-with-c-string path (lambda (p) (= 0 (c-access p 2)))))

  (define said-no-folders? #f)

  (define (sync! path)
    "Returns when the file or folder PATH, with what a folder names, would outlast a loss of power. Some file systems sync
no folders, such as some on a network: that is said once, and all goes on."
    (let* ([fd (call-with-c-string path (lambda (p) (c-open p 0)))]
           [synced (if (< fd 0) -1 (c-sync fd))])
      (unless (< fd 0) (c-close fd))
      (unless (= synced 0)
        (cond
          [(not (file-directory? path)) (errorf #f "~a could not be synced" path)]
          [(not said-no-folders?)
           (set! said-no-folders? #t)
           (fprintf (current-error-port)
             "chai: ~a cannot be synced, so a loss of power may undo what was last done here\n" path)
           (flush-output-port (current-error-port))]))))

  (define (make-folders! path)
    "Makes the folder PATH and those above it that are missing, so that they outlast a loss of power."
    (unless (or (string=? path "") (file-directory? path))
      (make-folders! (path-parent path))
      ;; Another process or thread can make it between the look and the call.
      (guard (c [(file-directory? path) (void)]) (mkdir path #o700))
      (let ([above (path-parent path)]) (sync! (if (string=? above "") "." above))))))
