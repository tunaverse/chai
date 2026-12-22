;;; What is too large for a record is a file beside the database, named by its
;;; contents, so that a fork can share it and one sent twice is kept once.
(library (agent files)
  (export content->parts parts->content parts-text bounded-parts text-parts
    file-path make-files-folder! write-files! delete-files! kept-files
    work-folder remove-work-folder!)
  (import (chezscheme) (digest) (host) (ai) (agent json) (agent system))

  (define (files-folder folder) (path-join folder "files"))
  (define (file-path folder name) (path-join (files-folder folder) name))

  ;; What a call may keep while it runs.
  (define work-folder
    (case-lambda
      [(folder) (path-join folder "calls")]
      [(folder session) (path-join (work-folder folder) session)]
      [(folder session call) (path-join (work-folder folder session) call)]))
  (define (remove-work-folder! . where) (remove-tree! (apply work-folder where)))

  (define (content-name bytes)
    (apply string-append
      (map (lambda (byte) (string-downcase (format "~2,'0x" byte)))
           (bytevector->u8-list (digest sha256 bytes)))))

  (define digit-values
    (let ([values (make-bytevector 128 0)])
      (string-for-each
        (let ([next 0])
          (lambda (c)
            (bytevector-u8-set! values (char->integer c) next)
            (set! next (fx+ next 1))))
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
      values))

  ;; Of text that the message library made, so whole and without line breaks.
  (define (base64->bytes text)
    (let* ([n (string-length text)]
           [padding (let loop ([i n])
                      (if (and (fx> i 0) (char=? (string-ref text (fx- i 1)) #\=))
                          (loop (fx- i 1))
                          (fx- n i)))]
           [size (fx- (fx* 3 (fxquotient n 4)) padding)]
           [bytes (make-bytevector size)])
      (define (digit i) (bytevector-u8-ref digit-values (char->integer (string-ref text i))))
      (define (put! i value) (when (fx< i size) (bytevector-u8-set! bytes i (fxlogand value 255))))
      (do ([i 0 (fx+ i 4)] [at 0 (fx+ at 3)]) ((fx>= i n) bytes)
        (let ([group (fxlogor (fxsll (digit i) 18) (fxsll (digit (fx+ i 1)) 12)
                       (fxlogor (fxsll (digit (fx+ i 2)) 6) (digit (fx+ i 3))))])
          (put! at (fxsrl group 16))
          (put! (fx+ at 1) (fxsrl group 8))
          (put! (fx+ at 2) group)))))

  (define (text-parts text) (vector (object (field "type" "text") (field "text" text))))

  ;; CONTENT is what user-message takes: a string, or texts, images and
  ;; documents. Gives the parts as a record holds them, and the files they
  ;; name, each (NAME . BYTES).
  (define (content->parts content)
    (let loop ([rest (items (json-ref (message->json (user-message content)) "parts"))]
               [parts '()] [files '()])
      (cond
        [(null? rest) (values (list->vector (reverse parts)) files)]
        [(json-ref (car rest) "data")
         => (lambda (data)
              (let* ([bytes (base64->bytes data)] [name (content-name bytes)])
                (loop (cdr rest)
                  (cons (append (without-fields (car rest) '("data")) (field "file" name)) parts)
                  (cons (cons name bytes) files))))]
        [else (loop (cdr rest) (cons (car rest) parts) files)])))

  (define (file-bytes path)
    (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
      (if (eof-object? bytes) (bytevector) bytes)))

  (define (parts->content folder parts)
    (map (lambda (part)
           (define (get name) (json-ref part name))
           (define (from-file make)
             (let ([path (file-path folder (get "file"))])
               (if (file-exists? path)
                   (make (file-bytes path))
                   (make-text (format "(the ~a is no longer there)" (get "type"))))))
           (case (get "type")
             [("image") (from-file (lambda (bytes) (make-image (get "media-type") bytes)))]
             [("document")
              (from-file (lambda (bytes) (make-document (get "media-type") bytes (get "name"))))]
             [else (make-text (get "text"))]))
         (items parts)))

  (define (parts-text parts)
    (apply string-append
      (map (lambda (part) (or (json-ref part "text") (format "(~a)" (json-ref part "type"))))
           (items parts))))

  ;; ---------------------------------------------------------------- long text

  (define longest-text 40000)
  ;; A cut moves at most this far to fall between two lines.
  (define longest-line 2000)

  (define (line-end-before text at)
    (let loop ([i at])
      (cond
        [(or (fx= i 0) (fx< i (fx- at longest-line))) at]
        [(char=? (string-ref text (fx- i 1)) #\newline) i]
        [else (loop (fx- i 1))])))
  (define (line-start-after text at)
    (let ([n (string-length text)])
      (let loop ([i at])
        (cond
          [(or (fx>= i n) (fx> i (fx+ at longest-line))) at]
          [(char=? (string-ref text (fx- i 1)) #\newline) i]
          [else (loop (fx+ i 1))]))))

  ;; The parts with the middle of a long text left out, and the files that
  ;; have the whole of each.
  (define (bounded-parts folder parts)
    (let* ([lengths (map (lambda (part) (string-length (or (json-ref part "text") ""))) (items parts))]
           [half (div longest-text (* 2 (max 1 (length (remv 0 lengths)))))])
      (if (<= (apply + lengths) longest-text)
          (values parts '())
          (let loop ([rest (items parts)] [done '()] [files '()])
            (cond
              [(null? rest) (values (list->vector (reverse done)) files)]
              [(<= (string-length (or (json-ref (car rest) "text") "")) (* 2 half))
               (loop (cdr rest) (cons (car rest) done) files)]
              [else
               (let* ([text (json-ref (car rest) "text")] [bytes (string->utf8 text)]
                      [name (content-name bytes)] [n (string-length text)]
                      [end (line-end-before text half)] [start (line-start-after text (- n half))])
                 (loop (cdr rest)
                   (cons
                     (object (field "type" "text")
                       (field "text"
                         (format "~a\n[~a characters are left out here. The whole is in ~a]\n~a"
                           (substring text 0 end) (- start end) (file-path folder name)
                           (substring text start n)))
                       (field "file" name))
                     done)
                   (cons (cons name bytes) files)))])))))

  ;; ---------------------------------------------------------------- the folder

  (define (write-file! folder name bytes)
    (let ([path (file-path folder name)])
      (unless (file-exists? path)
        (let* ([temporary (string-append path ".new")]
               [port (open-file-output-port temporary (file-options no-fail) (buffer-mode none))])
          (dynamic-wind
            void
            (lambda ()
              (put-bytevector port bytes)
              (let ([errno (host-sync-file! (port-file-descriptor port))])
                (unless (eqv? errno 0)
                  (raise
                    (condition (make-i/o-write-error)
                      (make-message-condition
                        (format "~a: ~a" path (host-error-message errno))))))))
            (lambda () (close-port port)))
          (rename-file temporary path)))))

  (define (make-files-folder! folder) (ensure-folder! (files-folder folder)))

  (define (write-files! folder files)
    (unless (null? files)
      (for-each (lambda (file) (write-file! folder (car file) (cdr file))) files)
      (sync-folder! (files-folder folder))))

  (define (delete-files! folder names)
    (for-each
      (lambda (name)
        (let ([path (file-path folder name)]) (when (file-exists? path) (delete-file path))))
      names))

  (define (kept-files folder)
    (directory-list (files-folder folder))))
