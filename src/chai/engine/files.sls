;;; What is too large for a record is a file beside the database, named by its
;;; contents, so that a fork can share it and one sent twice is kept once.
(library (chai engine files)
  (export content->parts parts->content given->content bounded-parts files-named content-name?
    files-folder make-files-folder! write-files! delete-files! kept-files older-file? work-folder remove-work-folder!)
  (import (chezscheme) (digest) (host) (ai) (chai engine json) (chai engine system))

  (define (files-folder folder) (path-join folder "files"))
  (define (file-path folder name) (path-join (files-folder folder) name))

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

  (define (count-from-end text c)
    (let ([n (string-length text)])
      (let loop ([i n])
        (if (and (fx> i 0) (char=? (string-ref text (fx- i 1)) c)) (loop (fx- i 1)) (fx- n i)))))

  ;; Of whole text without line breaks.
  (define (base64->bytes text)
    (let* ([n (string-length text)] [padding (count-from-end text #\=)]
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

  (define (base64? text)
    (let* ([n (string-length text)] [padding (if (fx= n 0) 0 (count-from-end text #\=))])
      (and (fx= 0 (fxmodulo n 4)) (fx<= padding 2)
           (let loop ([i 0])
             (or (fx= i (fx- n padding))
                 (let ([c (string-ref text i)])
                   (and (char<? c #\x80)
                        (or (char=? c #\A)
                            (not (fx= 0 (bytevector-u8-ref digit-values (char->integer c)))))
                        (loop (fx+ i 1)))))))))

  (define (content-name? name)
    (define (digit? c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f)))
    (and (string? name) (fx= (string-length name) 64) (for-all digit? (string->list name))))

  ;; What a client gives, a string or parts as message->json writes them. A
  ;; part may name a file of ours in place of its data, as one that a client
  ;; was given back does.
  (define (given->content folder given)
    (define (wrong what) (assertion-violation 'content what))
    (define (part->content part)
      (define (text name)
        (let ([value (json-ref part name)])
          (if (string? value) value (wrong (string-append "a part's " name " must be a string")))))
      (define (bytes)
        (let ([name (json-ref part "file")])
          (cond
            [(not name)
             (if (base64? (text "data"))
                 (base64->bytes (text "data"))
                 (wrong "a part's data must be base64"))]
            [(and (content-name? name) (file-exists? (file-path folder name)))
             (file-bytes (file-path folder name))]
            [else (wrong "a part names a file that is not there")])))
      (case (json-ref part "type")
        [("text") (make-text (text "text"))]
        [("image") (make-image (text "media-type") (bytes))]
        [("document") (make-document (text "media-type") (bytes) (text "name"))]
        [else (wrong "a part is a text, an image or a document")]))
    (cond
      [(string? given) given]
      [(and (vector? given) (> (vector-length given) 0)) (map part->content (vector->list given))]
      [else (wrong "it must be a string or a list of parts")]))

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

  ;; The files that parts name, for a record that names them after another
  ;; one did, so that they are there.
  (define (files-named parts)
    (apply append
      (map (lambda (part) (let ([name (json-ref part "file")]) (if name (list (cons name #f)) '()))) (items parts))))

  (define (delete-files! folder names)
    (for-each
      (lambda (name)
        (let ([path (file-path folder name)]) (when (file-exists? path) (delete-file path))))
      names))

  (define (kept-files folder)
    (directory-list (files-folder folder)))

  (define (older-file? folder name seconds)
    (let ([path (file-path folder name)])
      (and (file-exists? path) (< (time-second (file-modification-time path)) seconds)))))
