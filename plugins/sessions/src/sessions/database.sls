#!chai
(plugin (sessions database))
(import (chai) (json) (sqlite) (sessions places) (sessions conditions))

;; docs/records.md describes this form of what is saved. Once released, any change takes another number.
(define form 1)
(define %application #x43686169)

(define %folder (data-folder))
(define path (string-append %folder "/sessions.db"))

;;; What a record holds

(define (%count? x) (and (fixnum? x) (fx>= x 0)))
(define (%object? x) (and (list? x) (for-all (lambda (e) (and (pair? e) (string? (car e)))) x)))
(define (%vector-of ok?) (lambda (x) (and (vector? x) (for-all ok? (vector->list x)))))
(define (%absolute? x) (and (string? x) (> (string-length x) 0) (char=? (string-ref x 0) #\/)))

(define (valid-id? x)
  "Whether X can name a session. A name is also that of a folder, which holds 255 bytes."
  (and (string? x) (> (string-length x) 0) (<= (bytevector-length (string->utf8 x)) 200) (not (member x '("." "..")))
       (for-all (lambda (c) (not (or (char=? c #\/) (char-whitespace? c) (char<? c #\space)))) (string->list x))))

(define (%outcome? x) (and (member x '("done" "failed" "refused" "unknown" "not run" "stopped" "background")) #t))
(define (%cost? x) (and (real? x) (>= x 0)))
;; A picture is a file of the folder pictures, named by its content.
(define (%image? x) (and (%object? x) (= (length x) 2) (assoc "type" x) (assoc "file" x) (for-all (lambda (e) (string? (cdr e))) x)))
(define (%part? x) (and (%object? x) (let ([type (assoc "type" x)]) (and type (string? (cdr type))))))
;; Any JSON value.
(define (%data? x) #t)

;; The account that is to be signed in to before a failed request can be made.
(define (%sign-in? x)
  (and (%object? x) (let ([v (assoc "vendor" x)] [a (assoc "account" x)]) (and v a (string? (cdr v)) (string? (cdr a))))))

;; What is known of a model's reply, and of what it took. The parts are in the order they came, a signed one as the
;; vendor signed it; usage is split as the vendor splits it, and price is what a million tokens cost then.
(define %reply-fields
  `(("format" ,string? optional) ("vendor" ,string? optional) ("account" ,string? optional)
    ("model" ,string? optional) ("served-model" ,string? optional) ("parts" ,(%vector-of %part?) optional)
    ("stop" ,string? optional) ("vendor-stop" ,string? optional) ("usage" ,%object? optional)
    ("cost" ,%cost? optional) ("price" ,%object? optional) ("tokens" ,%count? optional) ("id" ,string? optional)
    ("failure" ,%object? optional) ("vendor-data" ,%object? optional) ("effort" ,string? optional)))
(define (%required names fields)
  (map (lambda (field) (if (member (car field) names) (list (car field) (cadr field)) field)) fields))

;; (type (field check) ...), with optional after the check of a field that may be left out.
(define %shapes
  `(("created" ("folder" ,%absolute?) ("title" ,string? optional) ("parent" ,valid-id? optional)
      ("depth" ,%count? optional) ("call" ,string? optional) ("tools" ,(%vector-of string?) optional)
      ("copy-of" ,valid-id? optional) ("model" ,string? optional) ("effort" ,string? optional))
    ;; outcome, data and images are of a command or an agent that has ended.
    ("message" ("from" ,string?) ("text" ,string?) ("call" ,string? optional)
      ("images" ,(%vector-of %image?) optional) ("after" ,boolean? optional) ("outcome" ,%outcome? optional)
      ("data" ,%data? optional) ("expanded" ,string? optional))
    ;; A try of a request that was given up for another, and what it took.
    ("tried" ("asked" ,%count? optional) ("why" ,string?) ("kind" ,string?) ,@%reply-fields)
    ;; What the model is told from here on beside the conversation, each a file of the folder told.
    ("told" ("system" ,(%vector-of string?)) ("tools" ,string?))
    ("taken-back" ("message" ,%count?))
    ("sent-on" ("messages" ,(%vector-of %count?)))
    ("asked" ("takes" ,(%vector-of %count?)) ("turn" ,%count?))
    ("reply" ("asked" ,%count?) ,@(%required '("parts" "stop" "vendor" "model") %reply-fields))
    ("failed" ("asked" ,%count? optional) ("why" ,string?) ("kind" ,string?) ("too-long" ,boolean? optional) ("retry-at" ,%count? optional)
      ("sign-in" ,%sign-in? optional) ,@%reply-fields)
    ("started" ("call" ,string?))
    ("ended" ("call" ,string?) ("outcome" ,%outcome?) ("text" ,string?) ("images" ,(%vector-of %image?) optional)
      ("data" ,%data? optional))
    ("stop")
    ("turn-ended" ("why" ,string?) ("waits" ,boolean?))
    ("restarted")
    ("question" ("call" ,string?) ("text" ,string?) ("choices" ,(%vector-of string?) optional))
    ("answer" ("question" ,%count?) ("text" ,string?))
    ("label" ("on" ,%count?) ("text" ,string? optional))
    ("room-wanted" ("words" ,string? optional))
    ("summary" ("text" ,string?) ("from" ,%count? optional) ,@(%required '("tokens") %reply-fields))
    ("setting" ("model" ,string? optional) ("effort" ,string? optional) ("title" ,string? optional))
    ("move-asked" ("to" ,%count?) ("from" ,%count?) ("instructions" ,string? optional))
    ("move-failed" ("to" ,%count?) ("why" ,string?))
    ;; With the summary of the branch left, and what is known of the reply that wrote it.
    ("moved" ("to" ,%count?) ("from" ,%count?) ("told" ,string? optional) ("summary" ,string? optional)
      ,@%reply-fields)
    ("forked" ("at" ,%count?) ("told" ,string?))
    ;; A plugin's own, which a Chai without that plugin keeps and passes over.
    ("note" ("plugin" ,string?) ("data" ,%data?))))

(define (check-record! type body reading?)
  "Raises unless a record of the type TYPE can hold BODY. When READING?, a field that a later Chai added is passed over."
  (let ([shape (assoc type %shapes)])
    (unless shape (errorf #f "there is no record of the type ~s" type))
    (unless (%object? body) (errorf #f "a ~a record holds an object, not ~s" type body))
    (for-each
      (lambda (field)
        (let ([found (assoc (car field) body)])
          (cond
            [found
             (unless ((cadr field) (cdr found))
               (errorf #f "the ~a of a ~a record cannot be ~s" (car field) type (cdr found)))]
            [(null? (cddr field)) (errorf #f "a ~a record needs ~a" type (car field))])))
      (cdr shape))
    (unless reading?
      (for-each
        (lambda (e) (unless (assoc (car e) (cdr shape)) (errorf #f "a ~a record has no ~a" type (car e))))
        body))))

;;; Opening

(define (damage? c)
  "Whether C says that the file itself is bad, which no later try mends."
  (and (sqlite-error? c) (and (memv (fxand (sqlite-error-code c) #xff) '(11 26)) #t)))

;; What time does not mend is left in the file refused, so that the service does not start Chai over and over to no end.
;; Whoever starts it by hand takes the file away.
(define (refuse! lasting? message . irritants)
  (let ([why (format "~a ~?; nothing was changed" path message irritants)])
    (report-warning 'sessions "~a" why)
    (when lasting?
      (guard (c [(i/o-error? c) (void)])
        (call-with-output-file (string-append %folder "/refused") (lambda (out) (put-string out why)) 'replace)))
    (exit 1)))

;; Two that act for the same sessions would do everything twice.
(define %lock
  (begin
    (make-folders! %folder)
    (let ([port (open-file-output-port (string-append %folder "/lock") (file-options no-fail no-truncate)
                  (buffer-mode none))])
      (unless (= 0 (flock! (port-file-descriptor port) 6))
        (report-warning 'sessions "another Chai uses ~a" %folder)
        (exit 1))
      port)))

(define %schema "
  CREATE TABLE session(id TEXT PRIMARY KEY, parent TEXT, busy INTEGER NOT NULL, expected INTEGER NOT NULL,
    asks INTEGER NOT NULL,
    active INTEGER NOT NULL, title TEXT) STRICT;
  CREATE TABLE record(session TEXT NOT NULL, n INTEGER NOT NULL, type TEXT NOT NULL, key TEXT, time INTEGER NOT NULL,
    copied INTEGER, body TEXT NOT NULL, PRIMARY KEY(session, n)) STRICT, WITHOUT ROWID;
  CREATE UNIQUE INDEX record_key ON record(session, key) WHERE key IS NOT NULL;")

(define (%check-form! c)
  (let ([application (sqlite-value c "PRAGMA application_id")] [found (sqlite-value c "PRAGMA user_version")])
    (cond
      [(and (= application 0) (= found 0) (= 0 (sqlite-value c "SELECT count(*) FROM sqlite_schema")))
       (sqlite-call-with-transaction c
         (lambda ()
           (sqlite-execute-script c
             (format "~a PRAGMA application_id = ~a; PRAGMA user_version = ~a;" %schema %application form)))
         'immediate)]
      [(not (= application %application))
       (refuse! #t "was not made by this Chai but by an earlier one or another program")]
      [(> found form) (refuse! #t "was written by a newer Chai, in form ~a, and this one reads form ~a" found form)]
      [(not (= found form)) (refuse! #t "says that it has form ~a, which no Chai writes" found)]
      [else
       (let ([said (sqlite-value c "PRAGMA quick_check")])
         (unless (string=? said "ok") (refuse! #t "is damaged: ~a" said)))])))

(define (%connect)
  (let ([c (sqlite-open path)])
    (sqlite-set-busy-timeout! c 5000)
    c))

;; Used by the one thread that writes, once this body has run. Nothing may be written to it before its form is known.
(define %writer
  (guard (c [(sqlite-error? c) (refuse! (damage? c) "cannot be read: ~a" (condition-text c))])
    (let ([c (%connect)])
      (%check-form! c)
      (sqlite-value c "PRAGMA journal_mode = WAL")
      (sqlite-execute c "PRAGMA synchronous = FULL")
      ;; Without it macOS leaves what was written in the disk's own memory.
      (sqlite-execute c "PRAGMA fullfsync = 1")
      c)))

;;; Reading

(define %reader (%connect))
(define %reader-mutex (make-mutex))
(define (%read sql . arguments) (with-mutex %reader-mutex (apply sqlite-rows %reader sql arguments)))

(define (%record session row)
  (let ([n (vector-ref row 0)] [type (vector-ref row 1)])
    (guard (c [(not (cancelled? c)) (errorf #f "session ~a is damaged at record ~a: ~a" session n (condition-text c))])
      (let ([body (string->json (vector-ref row 4))])
        (check-record! type body #t)
        (vector n type (vector-ref row 2) (vector-ref row 3) body (vector-ref row 5))))))

(define %select "SELECT n, type, key, time, body, copied FROM record WHERE session = ? AND n > ? ORDER BY n")

(define (records session after)
  "The records of SESSION after number AFTER: vectors of number, type, key or #f, time, body, and when it was copied
here or #f."
  (map (lambda (row) (%record session row)) (%read %select session after)))

(define (children session)
  (map (lambda (row) (vector-ref row 0)) (%read "SELECT id FROM session WHERE parent = ? ORDER BY active" session)))
(define (expected? session) (pair? (%read "SELECT 1 FROM session WHERE id = ? AND expected = 1" session)))
(define (busy) (map (lambda (row) (vector-ref row 0)) (%read "SELECT id FROM session WHERE busy = 1")))

(define (all)
  (fold-right
    (lambda (row found)
      (guard (c [(not (cancelled? c)) (report c) found])
        (let ([about (vector-ref (%record (vector-ref row 0) (vector 1 "created" #f 0 (vector-ref row 3) #f)) 4)]
              [title (vector-ref row 5)])
          (cons (vector (vector-ref row 0) (vector-ref row 1) (= 1 (vector-ref row 2))
                  ;; The name the user gave it since, in the place of the one it was made with.
                  (if title
                      (cons (cons "title" title) (remp (lambda (f) (string=? (car f) "title")) about))
                      about)
                  (vector-ref row 4))
            found))))
    '()
    (%read "SELECT s.id, s.parent, s.busy, r.body, s.asks, s.title FROM session s \
            JOIN record r ON r.session = s.id AND r.n = 1 ORDER BY s.active DESC")))

;;; Writing, for the thread that writes

(define (writer-records session after)
  (map (lambda (row) (%record session row)) (sqlite-rows %writer %select session after)))

(define (keyed? session key)
  (pair? (sqlite-rows %writer "SELECT 1 FROM record WHERE session = ? AND key = ?" session key)))

(define %select-keyed "SELECT n, type, key, time, body, copied FROM record WHERE session = ? AND key = ?")
(define (keyed-record session key)
  "The record of SESSION that has KEY, or #f."
  (let ([rows (%read %select-keyed session key)])
    (and (pair? rows) (%record session (car rows)))))
(define (writer-keyed-record session key)
  (let ([rows (sqlite-rows %writer %select-keyed session key)])
    (and (pair? rows) (%record session (car rows)))))

(define (transaction thunk) (sqlite-call-with-transaction %writer thunk 'immediate))

(define (%now)
  (let ([t (current-time 'time-utc)]) (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))

;; TIME is that of a record that is copied, else #f.
(define (insert! session n type key body time)
  (sqlite-execute %writer "INSERT INTO record(session, n, type, key, body, time, copied) VALUES (?, ?, ?, ?, ?, ?, ?)"
    session n type key (utf8->string (json->bytevector body)) (or time (%now)) (and time (%now))))

(define (index! session parent busy? expected? asks title)
  (sqlite-execute %writer
    "INSERT INTO session VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7) \
     ON CONFLICT(id) DO UPDATE SET busy = ?3, expected = ?4, asks = ?5, active = ?6, title = ?7"
    session parent (if busy? 1 0) (if expected? 1 0) asks (%now) title))
