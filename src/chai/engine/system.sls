(library (chai engine system)
  (export random-id random-hex seconds-now milliseconds-now monotonic-milliseconds pause! deadline-after
    boot-id lock-file! absolute-path? plain-path path-join ensure-folder! remove-tree! sync-folder!)
  (import (chezscheme) (host))

  (define c-getentropy
    (begin
      (load-shared-object #f)
      (foreign-procedure "getentropy" (u8* size_t) int)))
  (define c-open (foreign-procedure __errno (__varargs_after 2) "open" (string int) int))
  (define c-close (foreign-procedure "close" (int) int))
  (define c-flock (foreign-procedure "flock" (int int) int))
  (define c-fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))

  (define lock-exclusive-nonblocking 6)
  (define set-descriptor-flags 2)
  (define close-on-exec 1)

  ;; Of N random bytes, at most 256.
  (define (random-hex n)
    (let ([bytes (make-bytevector n)])
      (unless (fx= 0 (c-getentropy bytes n)) (error 'random-hex "the system gave no random bytes"))
      (let ([digits (number->string (bytevector-uint-ref bytes 0 'big n) 16)])
        (string-append (make-string (fx- (fx* 2 n) (string-length digits)) #\0)
          (string-downcase digits)))))
  (define (random-id) (random-hex 8))

  (define (seconds-now) (time-second (current-time 'time-utc)))

  (define (milliseconds-now)
    (let ([t (current-time 'time-utc)])
      (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))

  (define (monotonic-milliseconds)
    (let ([t (current-time 'time-monotonic)])
      (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))

  (define (duration ms)
    (let ([ms (max 0 (exact (ceiling ms)))])
      (make-time 'time-duration (* 1000000 (mod ms 1000)) (div ms 1000))))

  (define (pause! ms) (sleep (duration ms)))

  (define (deadline-after ms) (add-duration (current-time 'time-utc) (duration ms)))

  (define linux-boot-id "/proc/sys/kernel/random/boot_id")

  (define (boot-id)
    (if (file-exists? linux-boot-id)
        (call-with-input-file linux-boot-id get-line)
        (let ([buffer (make-bytevector 64 0)] [size (make-bytevector 8)])
          (bytevector-u64-native-set! size 0 64)
          (unless (fx= 0 ((foreign-procedure "sysctlbyname" (string u8* u8* uptr size_t) int)
                          "kern.bootsessionuuid" buffer size 0 0))
            (error 'boot-id "the system does not tell when it was started"))
          (let loop ([i 0])
            (if (fx= 0 (bytevector-u8-ref buffer i))
                (utf8->string (bytevector-truncate! buffer i))
                (loop (fx+ i 1)))))))

  ;; A port that holds the lock until it is closed, or #f when another has
  ;; it. A command that a tool starts must not inherit the lock, as commands
  ;; outlive the engine.
  (define (lock-file! path)
    (let* ([port (open-file-output-port path (file-options no-fail no-truncate) (buffer-mode none))]
           [fd (port-file-descriptor port)])
      (c-fcntl fd set-descriptor-flags close-on-exec)
      (if (fx= 0 (c-flock fd lock-exclusive-nonblocking))
          port
          (begin (close-port port) #f))))

  ;; Chez's own is true of "~/x", which the system takes for a relative one.
  (define (absolute-path? path)
    (and (string? path) (> (string-length path) 0) (char=? (string-ref path 0) #\/)))

  (define (components path)
    (let loop ([i 0] [from 0] [found '()])
      (define (with) (if (= from i) found (cons (substring path from i) found)))
      (cond
        [(= i (string-length path)) (reverse (with))]
        [(char=? (string-ref path i) #\/) (loop (+ i 1) (+ i 1) (with))]
        [else (loop (+ i 1) from found)])))

  ;; Without . and .. and doubled or last slashes.
  (define (plain-path path)
    (let loop ([rest (components path)] [kept '()])
      (cond
        [(null? rest)
         (if (null? kept)
             "/"
             (apply string-append (map (lambda (c) (string-append "/" c)) (reverse kept))))]
        [(string=? (car rest) ".") (loop (cdr rest) kept)]
        [(string=? (car rest) "..") (loop (cdr rest) (if (null? kept) '() (cdr kept)))]
        [else (loop (cdr rest) (cons (car rest) kept))])))

  (define (path-join first . rest)
    (fold-left (lambda (whole part) (string-append whole "/" part)) first rest))

  (define (ensure-folder! path)
    (unless (or (string=? path "") (file-directory? path))
      (ensure-folder! (path-parent path))
      (guard (c [(file-directory? path) (void)])
        (mkdir path #o700))))

  (define (remove-tree! path)
    (cond
      [(and (file-directory? path) (not (file-symbolic-link? path)))
       (for-each (lambda (name) (remove-tree! (path-join path name))) (directory-list path))
       (delete-directory path)]
      [(or (file-exists? path) (file-symbolic-link? path)) (delete-file path)]))

  ;; A new file's name reaches the disk only with its folder.
  (define (sync-folder! path)
    (let-values ([(fd errno) (c-open path 0)])
      (when (fx< fd 0) (errorf 'sync-folder! "~a: ~a" path (host-error-message errno)))
      (let ([errno (host-sync-file! fd)])
        (c-close fd)
        (unless (eqv? errno 0) (errorf 'sync-folder! "~a: ~a" path (host-error-message errno)))))))
