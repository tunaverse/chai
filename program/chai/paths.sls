(library (chai paths)
  (export home-of path-for expanded-path plain-path real-path folders-to in-folder within? make-folder! file-stamp file-bytes
    hash-of)
  (import (chezscheme) (digest) (host) (chai plugin) (only (chai engine system) plain-path))

  ;; As the session's commands would find it.
  (define (home-of environment)
    (cond
      [(assoc "HOME" environment) => cdr]
      [else (or (host-user-home) (error 'path "you have no home folder"))]))

  (define (in-folder folder name) (if (string=? folder "/") (string-append "/" name) (string-append folder "/" name)))

  ;; Chez's path-absolute? is true of "~/x", which nothing below it expands.
  (define (expanded-path path folder home)
    (define n (string-length path))
    (cond
      [(= n 0) folder]
      [(char=? (string-ref path 0) #\/) path]
      [(and (char=? (string-ref path 0) #\~) (or (= n 1) (char=? (string-ref path 1) #\/)))
       (string-append home (substring path 1 n))]
      [else (in-folder folder path)]))

  ;; What CALL means by GIVEN, for whoever judges it and whoever opens it: the
  ;; system would follow a link before the .. after it.
  (define (path-for call given)
    (plain-path (expanded-path given (call-folder call) (home-of (call-environment call)))))

  ;; The file behind any links, or where it would be made.
  (define (real-path path)
    (or (host-real-path path)
        (let ([folder (path-parent path)])
          (if (or (string=? folder path) (string=? folder ""))
              path
              (in-folder (real-path folder) (path-last path))))))

  ;; The folder and all that it is in, the outermost first.
  (define (folders-to folder)
    (let loop ([folder folder] [found '()])
      (let ([parent (path-parent folder)])
        (if (or (string=? parent folder) (string=? parent ""))
            (cons folder found)
            (loop parent (cons folder found))))))

  (define (make-folder! folder)
    (unless (file-directory? folder)
      (make-folder! (path-parent folder))
      (guard (c [(file-directory? folder) (void)]) (mkdir folder))))

  ;; Another one once the file was changed; #f when there is none to read.
  (define (file-stamp path)
    (guard (c [(i/o-error? c) #f])
      (let ([time (file-modification-time path)])
        (list path (time-second time) (time-nanosecond time)
          (call-with-port (open-file-input-port path) port-length)))))

  (define (file-bytes path)
    (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)]) (if (eof-object? bytes) (bytevector) bytes)))
  (define (hash-of bytes) (format "~(~64,'0x~)" (bytevector-uint-ref (digest sha256 bytes) 0 'big 32)))

  (define (within? path folder)
    (let ([n (string-length folder)])
      (or (string=? folder "/") (string=? path folder)
          (and (> (string-length path) n) (string=? (substring path 0 n) folder)
               (char=? (string-ref path n) #\/))))))
