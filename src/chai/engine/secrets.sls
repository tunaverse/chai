;;; Not in the database, which is searched, exported and copied.
(library (chai engine secrets)
  (export save-secret! secret forget-secret!)
  (import (chezscheme) (json) (host) (chai engine system) (chai engine apart) (chai engine errors) (chai engine registry)
    (only (chai engine settings) json-value) (only (chai engine core) engine-folder))

  (define longest-name 200)

  ;; Capitals too, as some file systems take two names for one that differ only
  ;; by them.
  (define (file-name name)
    (define (plain? byte) (or (fx<= 97 byte 122) (fx<= 48 byte 57) (memv byte '(45 95))))
    (apply string-append
      (map (lambda (byte) (if (plain? byte) (string (integer->char byte)) (format "%~2,'0x" byte)))
           (bytevector->u8-list (string->utf8 name)))))

  (define (folder-of who) (path-join (engine-folder (engine-here who)) "secrets"))
  (define (path-of who name)
    (unless (and (string? name) (not (string=? name ""))) (assertion-violationf who "~s is not a name" name))
    (let ([file (file-name name)])
      (when (> (string-length file) longest-name) (assertion-violationf who "~s is too long a name" name))
      (path-join (folder-of who) file)))
  ;; What a kill in the middle of a change leaves, and nobody reads.
  (define (unfinished path) (string-append path ".new"))
  (define (delete-if-there! path) (when (file-exists? path) (delete-file path)))

  (define mutex (make-mutex))

  ;; VALUE is JSON. Once this returns it is on the disk. Whatever goes wrong,
  ;; what was there before stays whole, and no message has the value in it.
  (define (save-secret! name value)
    (define who 'save-secret!)
    (define path (path-of who name))
    (define new (unfinished path))
    (define bytes
      (guard (c [#t (assertion-violationf who "the value for ~s is not JSON" name)]) (json->bytevector (json-value value))))
    (undisturbed
      (with-mutex mutex
        (ensure-folder! (folder-of who))
        (sync-folder! (path-parent (folder-of who)))
        (delete-if-there! new)
        (let ([port (or (host-open-new-file new #o600 (buffer-mode none)) (error who "another program writes there" new))])
          (dynamic-wind
            void
            (lambda ()
              (put-bytevector port bytes)
              (let ([errno (host-sync-file! (port-file-descriptor port))])
                (unless (eqv? errno 0) (error who (format "~a: ~a" new (host-error-message errno))))))
            (lambda () (close-port port))))
        (rename-file new path)
        (sync-folder! (folder-of who))))
    (void))

  (define (secret name)
    (define path (path-of 'secret name))
    (guard (c [(json-error? c) (error 'secret "this cannot be read, and must be made again" name)])
      (with-mutex mutex
        (and (file-exists? path) (call-with-port (open-file-input-port path) json-read)))))

  (define (forget-secret! name)
    (define path (path-of 'forget-secret! name))
    (undisturbed
      (with-mutex mutex
        (when (file-exists? path)
          (delete-file path)
          (sync-folder! (folder-of 'forget-secret!)))
        (delete-if-there! (unfinished path))))
    (void)))
