(import (chezscheme) (test) (support) (scripted) (sqlite) (ai) (chai engine) (chai plugin) (chai engine json)
  (chai engine system) (chai engine files)
  (rename (chai engine storage) (open-storage open-database))
  (only (chai engine core) engine-store) (only (chai engine store) storage) (only (chai engine errors) condition-text))

(define-syntax with-folder
  (syntax-rules ()
    [(_ folder body ...)
     (let ([folder (new-folder)])
       (dynamic-wind void (lambda () body ...) (lambda () (remove-folder folder))))]))

(define (database folder) (path-join folder "data" "sessions.db"))
(define plugins (scripted-plugins (make-script '())))

(define (with-database folder procedure)
  (let ([c (sqlite-open (database folder))])
    (let ([result (procedure c)]) (sqlite-close c) result)))

(define (file-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))

(define (made folder)
  (call-with-engine folder plugins
    (lambda (engine)
      (for-each (lambda (id) (create-session! engine folder '() id) (say engine id "hello")) '("a" "b")))))

(test "one engine has a folder, until it is closed"
  (with-folder folder
    (call-with-engine folder plugins
      (lambda (engine) (check-raises error? (open-engine (path-join folder "data") plugins))))
    (call-with-engine folder plugins (lambda (engine) (check-equal? '() (list-sessions engine))))))

(test "the folder is the user's alone"
  (with-folder folder
    (made folder)
    (check-equal? #o700 (get-mode (path-join folder "data")))))

(test "what a session is stays the same when its engine is opened again"
  (with-folder folder
    (let ([before #f] [seen (lambda (engine) (session-state engine "a"))])
      (made folder)
      (call-with-engine folder plugins
        (lambda (engine)
          (change-settings! engine "a" '((name . "A") (effort . high) (environment . (("X" . "y")))))
          (move! engine "a" (said-id engine "a" "hello"))
          (set! before (seen engine))))
      (call-with-engine folder plugins
        (lambda (engine)
          (check-equal? before (seen engine))
          (say engine "a" "again")
          (check-equal? "ok again" (last-reply engine "a")))))))

(test "a closed engine says that it is closed"
  (with-folder folder
    (let ([engine (open-engine (path-join folder "data") plugins)])
      (create-session! engine folder '() "s")
      (close-engine engine)
      (check-equal? 'closed (call-refused (lambda () (send! engine "s" "x")))))))

(test "the database gives space back from the first version on"
  (with-folder folder
    (call-with-engine folder plugins
      (lambda (engine)
        (create-session! engine folder '() "s")
        (create-session! engine folder '() "small")
        (say engine "s" (make-string 3000000 #\a))
        (let ([size (lambda () (bytevector-length (file-bytes (database folder))))])
          (eventually "it grew" (lambda () (begin (say engine "small" "x") (> (size) 3000000))))
          (delete-session! engine "s")
          (eventually "it shrank" (lambda () (< (size) 1000000))))))
    (check-equal? 2 (with-database folder (lambda (c) (sqlite-value c "PRAGMA auto_vacuum"))))))

(define (refused-and-unchanged folder)
  (let ([before (file-bytes (database folder))])
    (check-raises error? (open-engine (path-join folder "data") plugins))
    (check (equal? before (file-bytes (database folder))))))

(test "a newer database, a damaged one and somebody else's are refused, and left as they are"
  (with-folder folder
    (made folder)
    (with-database folder (lambda (c) (sqlite-execute-script c "PRAGMA user_version = 99")))
    (refused-and-unchanged folder))
  (with-folder folder
    (ensure-folder! (path-join folder "data"))
    (call-with-output-file (database folder) (lambda (out) (display (make-string 5000 #\x) out)))
    (refused-and-unchanged folder))
  (with-folder folder
    (ensure-folder! (path-join folder "data"))
    (with-database folder (lambda (c) (sqlite-execute c "CREATE TABLE mine(x)")))
    (refused-and-unchanged folder)))

(test "a migration that fails changes nothing, and one that works is made once"
  (with-folder folder
    (let ([c (sqlite-open (path-join folder "x.db"))])
      (define (make-table c) (sqlite-execute c "CREATE TABLE t(x)"))
      (define (add-row c) (sqlite-execute c "INSERT INTO t VALUES (1)"))
      (define (version) (sqlite-value c "PRAGMA user_version"))
      (migrate! c (list make-table))
      (check-equal? 1 (version))
      (check-raises error? (migrate! c (list make-table add-row (lambda (c) (error 'migration "no")))))
      (check-equal? '(1 0) (list (version) (sqlite-value c "SELECT count(*) FROM t")))
      (migrate! c (list make-table add-row))
      (migrate! c (list make-table add-row))
      (check-equal? '(2 1) (list (version) (sqlite-value c "SELECT count(*) FROM t")))
      (sqlite-close c))))

(test "a record that cannot be read stops its own session only"
  (for-each
    (lambda (sql)
      (with-folder folder
        (made folder)
        (with-database folder (lambda (c) (sqlite-execute-script c sql)))
        (call-with-engine folder plugins
          (lambda (engine)
            (check-equal? 'unreadable (call-refused (lambda () (send! engine "a" "x"))))
            (check-equal? "unreadable" (get (session-state engine "a") "activity"))
            (check-equal? 2 (length (list-sessions engine)))
            (say engine "b" "again")
            (check-equal? "ok again" (last-reply engine "b"))))))
    '("INSERT INTO record(session, n, id, type, version, unknown, time, body) VALUES ('a', 9, 'x', 'from-later', 1, 'stop', 0, '{}')"
      "UPDATE record SET version = 2 WHERE session = 'a' AND n = 2"
      "UPDATE record SET body = '{\"parts\":' WHERE session = 'a' AND n = 2"
      "DELETE FROM record WHERE session = 'a' AND n = 4"
      "UPDATE record SET body = '{\"turn\":' WHERE session = 'a' AND type = 'turn-ended'"
      "UPDATE record SET body = 'x' WHERE session = 'a' AND type = 'user-message'")))

(test "a record of a later program that may be ignored keeps its number and its place"
  (with-folder folder
    (made folder)
    (with-database folder
      (lambda (c)
        (sqlite-execute-script c
          "INSERT INTO record(session, n, id, parent, type, version, unknown, time, body)
             SELECT 'a', 8, 'x', id, 'from-later', 1, 'ignore', 0, '{\"y\":1}' FROM record WHERE session = 'a' AND n = 7;
           INSERT INTO record(session, n, id, type, version, unknown, time, body)
             VALUES ('a', 9, 'z', 'of-the-session', 1, 'ignore', 0, '{}');
           UPDATE record SET version = 2, unknown = 'ignore' WHERE session = 'b' AND type = 'turn-ended'")))
    (call-with-engine folder plugins
      (lambda (engine)
        (check-equal? "x" (get (session-state engine "a") "end"))
        (say engine "a" "again")
        (check-equal? "ok again" (last-reply engine "a"))
        (check-equal? '("x" 10) (let ([r (list-ref (records engine "a") 10)]) (list (get r "parent") (- (get r "n") 1))))
        (move! engine "a" "x")
        (let-values ([(fork messages) (fork-session! engine "a" "x")])
          (say engine fork "more")
          (check (member "from-later" (types engine fork))))))))

(test "a reply that cannot be read, on a branch left behind, stops its own session only"
  (with-folder folder
    (made folder)
    (call-with-engine folder plugins
      (lambda (engine)
        (say engine "a" "more")
        (move! engine "a" (said-id engine "a" "hello"))
        (say engine "a" "other")))
    (with-database folder
      (lambda (c) (sqlite-execute c "UPDATE record SET body = '{' WHERE session = 'a' AND type = 'message' AND n < 8")))
    (call-with-engine folder plugins
      (lambda (engine)
        (let ([refused? (lambda (thunk) (check-equal? 'unreadable (call-refused thunk)))])
          (refused? (lambda () (send! engine "a" "x")))
          (refused? (lambda () (fork-session! engine "a")))
          (refused? (lambda () (session-tree engine "a"))))
        (say engine "b" "again")
        (delete-session! engine "a")
        (check-equal? 1 (length (list-sessions engine)))))))

(test "what a session that cannot be read had begun is kept for when it can"
  (with-folder folder
    (made folder)
    (with-database folder (lambda (c) (sqlite-execute c "UPDATE record SET body = '{' WHERE session = 'a' AND type = 'turn-ended'")))
    (ensure-folder! (path-join folder "data/calls/a/c1"))
    (ensure-folder! (path-join folder "data/calls/b/c1"))
    (call-with-engine folder plugins
      (lambda (engine) (check-equal? '("a") (directory-list (path-join folder "data/calls")))))))

(test "a folder whose engine could not be opened is free for the next"
  (with-folder folder
    (made folder)
    (for-each
      (lambda (table)
        (with-database folder (lambda (c) (sqlite-execute-script c (format "ALTER TABLE ~a RENAME TO away" table))))
        (check-raises (lambda (c) (not (contains? (condition-text c) "another Chai"))) (open-engine (path-join folder "data") plugins))
        (with-database folder (lambda (c) (sqlite-execute-script c (format "ALTER TABLE away RENAME TO ~a" table)))))
      '("meta" "session" "session"))
    (call-with-engine folder plugins (lambda (engine) (check-equal? 2 (length (list-sessions engine)))))))

(define (set-room! engine pages)
  (call-with-changes (storage (engine-store engine))
    (lambda (changes) (sqlite-value changes (format "PRAGMA max_page_count = ~a" pages)))))
(define (full? engine) (contains? (or (get (session-state engine "s") "reason") "") "nothing can be saved"))
(define (make-room! engine)
  (set-room! engine 1000000000)
  (eventually "there is room" (lambda () (not (full? engine)))))

(test "on a full disk a client is told, what was accepted stays, and the turn goes on when there is room"
  (with-folder folder
    (let* ([engine-box #f]
           [script (make-script '(("go" ((call "fill")) "end")))]
           [fill (tool "fill" (lambda (call) (set-room! engine-box 1) (done (make-string 30000 #\a))))])
      (parameterize ([console-error-port (open-output-string)])
        (call-with-engine folder (scripted-plugins script fill)
          (lambda (engine)
            (set! engine-box engine)
            (create-session! engine folder '() "s")
            (say engine "s" "a")
            (send! engine "s" "go")
            (eventually "the disk is full"
              (lambda () (full? engine)))
            (check-raises error? (send! engine "s" (make-string 30000 #\b)))
            (check-equal? 0 (vector-length (get (session-state engine "s") "queue")))
            (make-room! engine)
            (check-equal? 'idle (wait engine "s"))
            (check-equal? "end" (last-reply engine "s"))
            (check-equal? 1 (count-of "tool-result" engine "s"))))))))

;; What is small still fits into a page that is there.
(define (large-request) (make-string 30000 #\r))

(define (call-on-full-disk lines begun? more procedure)
  (with-folder folder
    (parameterize ([console-error-port (open-output-string)])
      (let ([engine (open-engine (path-join folder "data") (apply scripted-plugins (make-script lines) more))])
        (create-session! engine folder '() "s")
        (send! engine "s" "go")
        (eventually "it began" (lambda () (begun? engine)))
        (set-room! engine 1)
        (procedure engine)))))

(test "on a full disk a cancel is refused, and ends the tools and the reply all the same"
  (let ([told #f])
    (call-on-full-disk '(("go" ((call "runs")) "end")) (lambda (engine) (pair? (bodies engine "s" "tool-started")))
      (list
        (tool "runs" (lambda (call) (intend! call '()) (let loop () (pause! 2) (unless told (loop))) (done "x")) #f
          (lambda (call data) (set! told #t))))
      (lambda (engine)
        (check-raises error? (cancel-turn! engine "s" #f (large-request)))
        (eventually "the tool is told" (lambda () told))
        (make-room! engine)
        (check-equal? 'idle (wait engine "s"))
        (check-equal? '("done") (outcomes engine "s"))
        (close-engine engine))))
  (let ([stopped #f])
    (call-on-full-disk `(("go" ((slowly 10000 5) (do ,(lambda () (set! stopped #t))))))
      (lambda (engine) (equal? "replying" (get (session-state engine "s") "reason"))) '()
      (lambda (engine)
        (pause! 50)
        (check-raises error? (cancel-turn! engine "s" #f (large-request)))
        (eventually "the reply is stopped" (lambda () stopped))
        (make-room! engine)
        (check-equal? 'idle (wait engine "s"))
        (close-engine engine)))))

(test "many sessions save at once, and one that is refused does not touch the others"
  (with-folder folder
    (call-with-engine folder plugins
      (lambda (engine)
        (let ([ids (map (lambda (i) (format "s~a" i)) (iota 12))] [left 12] [mutex (make-mutex)] [refusals 0])
          (for-each
            (lambda (id)
              (fork-thread
                (lambda ()
                  (create-session! engine folder '() id)
                  (for-each
                    (lambda (i)
                      (send! engine id (format "m~a" i))
                      (when (eq? 'out-of-date (call-refused (lambda () (answer! engine id "none" "x"))))
                        (with-mutex mutex (set! refusals (+ refusals 1)))))
                    (iota 10))
                  (with-mutex mutex (set! left (- left 1))))))
            ids)
          (eventually "all are sent" (lambda () (with-mutex mutex (= left 0))))
          (check-equal? 120 refusals)
          (for-each
            (lambda (id)
              (wait engine id)
              (check-equal? "ok m9" (last-reply engine id))
              (let ([all (records engine id)])
                (check-equal? (map add1 (iota (length all))) (map (lambda (r) (get r "n")) all))))
            ids))))))

;;; ---------------------------------------------------------------- files

(define (parts-of content) (let-values ([(parts files) (content->parts content)]) parts))

(test "images and documents are files beside the database, and come back as they were"
  (with-folder folder
    (let* ([data (path-join folder "data")] [pdf (string->utf8 "%PDF-1.4 and more")]
           [picture (make-image "image/png" (tiny-png 9))]
           [content (list (make-text "a") picture (make-document "application/pdf" pdf "b.pdf"))])
      (call-with-engine folder plugins
        (lambda (engine)
          (create-session! engine folder '() "s")
          (say engine "s" content content)
          ;; Each once, though they were sent twice.
          (check-equal? 2 (length (directory-list (path-join data "files"))))
          (let ([back (parts->content data (parts-of content))])
            (check-equal? "a" (text-content (car back)))
            (check-equal? (image-base64 picture) (image-base64 (cadr back)))
            (check-equal? '("b.pdf") (list (document-name (caddr back))))
            (check-equal? (document-base64 (caddr content)) (document-base64 (caddr back))))))
      ;; What was written for a record that was then not saved goes.
      (call-with-output-file (path-join data "files" "left") (lambda (out) (display "x" out)))
      (call-with-engine folder plugins (lambda (engine) (void)))
      (check-equal? 2 (length (directory-list (path-join data "files"))))
      ;; One that is lost does not stop the session.
      (for-each (lambda (f) (delete-file (path-join data "files" f))) (directory-list (path-join data "files")))
      (let ([back (parts->content data (parts-of content))])
        (check-equal? "(the image is no longer there)" (text-content (cadr back)))))))

(test "files that another database names are kept while it is put aside"
  (with-folder folder
    (define (kept) (length (directory-list (path-join folder "data/files"))))
    (define (aside) (path-join folder "aside"))
    (define (move-database! from to)
      (for-each (lambda (end) (when (file-exists? (string-append from end)) (rename-file (string-append from end) (string-append to end))))
        '("" "-wal" "-shm")))
    (call-with-engine folder plugins
      (lambda (engine)
        (create-session! engine folder '() "s")
        (say engine "s" (list (make-image "image/png" (tiny-png 9))))))
    (move-database! (database folder) (aside))
    ;; Times are in seconds.
    (pause! 1100)
    (call-with-engine folder plugins
      (lambda (engine)
        (create-session! engine folder '() "new")
        (check-equal? 1 (kept))
        (create-session! engine folder '() "same")
        (say engine "same" (list (make-image "image/png" (tiny-png 9))))
        (delete-session! engine "same")))
    (call-with-engine folder plugins (lambda (engine) (void)))
    (check-equal? 1 (kept))
    (delete-file (database folder))
    (move-database! (aside) (database folder))
    (call-with-engine folder plugins (lambda (engine) (check-equal? "ok <image>" (string-append (last-reply engine "s") "<image>"))))
    (check-equal? 1 (kept))))

(test "bytes of every length come through"
  (with-folder folder
    (for-each
      (lambda (n)
        (let* ([bytes (make-bytevector (+ 24 n))])
          (do ([i 0 (+ i 1)]) ((= i (+ 24 n))) (bytevector-u8-set! bytes i (mod (* i 37) 256)))
          (bytevector-copy! (tiny-png 5) 0 bytes 0 24)
          (let-values ([(parts files) (content->parts (list (make-image "image/png" bytes)))])
            (check-equal? bytes (cdar files)))))
      '(0 1 2 3 4 5 250))))

(test "text over the limit is cut between lines and between characters, and shared among several"
  (let ([text (lambda (n) (vector (object (field "type" "text") (field "text" n))))])
    (let-values ([(parts files) (bounded-parts "/f" (text (make-string 40000 #\é)))])
      (check-equal? '() files))
    (let-values ([(parts files) (bounded-parts "/f" (text (make-string 40001 #\é)))])
      (check-equal? 1 (length files))
      (check-equal? 80002 (bytevector-length (cdar files)))
      (check (contains? (json-ref (vector-ref parts 0) "text") "[1 characters are left out here. The whole is in /f/files/")))
    (let-values ([(parts files)
                  (bounded-parts "/f" (list->vector (map (lambda (i) (vector-ref (text (make-string 30000 #\a)) 0)) (iota 4))))])
      (check (< (apply + (map (lambda (p) (string-length (json-ref p "text"))) (vector->list parts))) 42000)))))
