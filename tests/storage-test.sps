(import (chezscheme) (test) (support) (scripted) (sqlite) (ai) (agent) (agent plugin) (agent json)
  (agent system) (agent state) (agent files)
  (rename (agent storage) (open-storage open-database))
  (only (agent engine) agent-store) (only (agent store) storage) (only (agent errors) condition-text))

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
  (call-with-agent folder plugins
    (lambda (agent)
      (for-each (lambda (id) (create-session! agent folder '() id) (say agent id "hello")) '("a" "b")))))

(test "one agent has a folder, until it is closed"
  (with-folder folder
    (call-with-agent folder plugins
      (lambda (agent) (check-raises error? (open-agent (path-join folder "data") plugins))))
    (call-with-agent folder plugins (lambda (agent) (check-equal? '() (list-sessions agent))))))

(test "the folder is the user's alone"
  (with-folder folder
    (made folder)
    (check-equal? #o700 (get-mode (path-join folder "data")))))

(test "what a session is stays the same when its agent is opened again"
  (with-folder folder
    (let ([before #f] [seen (lambda (agent) (session-state agent "a"))])
      (made folder)
      (call-with-agent folder plugins
        (lambda (agent)
          (change-settings! agent "a" '((name . "A") (effort . high) (environment . (("X" . "y")))))
          (move! agent "a" (said-id agent "a" "hello"))
          (set! before (seen agent))))
      (call-with-agent folder plugins
        (lambda (agent)
          (check-equal? before (seen agent))
          (say agent "a" "again")
          (check-equal? "ok again" (last-reply agent "a")))))))

(test "a closed agent says that it is closed"
  (with-folder folder
    (let ([agent (open-agent (path-join folder "data") plugins)])
      (create-session! agent folder '() "s")
      (close-agent agent)
      (check-equal? 'closed (call-refused (lambda () (send! agent "s" "x")))))))

(test "the database gives space back from the first version on"
  (with-folder folder
    (call-with-agent folder plugins
      (lambda (agent)
        (create-session! agent folder '() "s")
        (create-session! agent folder '() "small")
        (say agent "s" (make-string 3000000 #\a))
        (let ([size (lambda () (bytevector-length (file-bytes (database folder))))])
          (eventually "it grew" (lambda () (begin (say agent "small" "x") (> (size) 3000000))))
          (delete-session! agent "s")
          (eventually "it shrank" (lambda () (< (size) 1000000))))))
    (check-equal? 2 (with-database folder (lambda (c) (sqlite-value c "PRAGMA auto_vacuum"))))))

(define (refused-and-unchanged folder)
  (let ([before (file-bytes (database folder))])
    (check-raises error? (open-agent (path-join folder "data") plugins))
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
        (call-with-agent folder plugins
          (lambda (agent)
            (check-equal? 'unreadable (call-refused (lambda () (send! agent "a" "x"))))
            (check-equal? "unreadable" (get (session-state agent "a") "activity"))
            (check-equal? 2 (length (list-sessions agent)))
            (say agent "b" "again")
            (check-equal? "ok again" (last-reply agent "b"))))))
    '("INSERT INTO record(session, n, id, type, version, time, body) VALUES ('a', 9, 'x', 'from-later', 1, 0, '{}')"
      "UPDATE record SET version = 2 WHERE session = 'a' AND n = 2"
      "UPDATE record SET body = '{\"parts\":' WHERE session = 'a' AND n = 2"
      "DELETE FROM record WHERE session = 'a' AND n = 4"
      "UPDATE record SET body = '{\"turn\":' WHERE session = 'a' AND type = 'turn-ended'"
      "UPDATE record SET body = 'x' WHERE session = 'a' AND type = 'user-message'")))

(test "a reply that cannot be read, on a branch left behind, stops its own session only"
  (with-folder folder
    (made folder)
    (call-with-agent folder plugins
      (lambda (agent)
        (say agent "a" "more")
        (move! agent "a" (said-id agent "a" "hello"))
        (say agent "a" "other")))
    (with-database folder
      (lambda (c) (sqlite-execute c "UPDATE record SET body = '{' WHERE session = 'a' AND type = 'message' AND n < 8")))
    (call-with-agent folder plugins
      (lambda (agent)
        (let ([refused? (lambda (thunk) (check-equal? 'unreadable (call-refused thunk)))])
          (refused? (lambda () (send! agent "a" "x")))
          (refused? (lambda () (fork-session! agent "a")))
          (refused? (lambda () (session-tree agent "a"))))
        (say agent "b" "again")
        (delete-session! agent "a")
        (check-equal? 1 (length (list-sessions agent)))))))

(test "what a session that cannot be read had begun is kept for when it can"
  (with-folder folder
    (made folder)
    (with-database folder (lambda (c) (sqlite-execute c "UPDATE record SET body = '{' WHERE session = 'a' AND type = 'turn-ended'")))
    (ensure-folder! (path-join folder "data/calls/a/c1"))
    (ensure-folder! (path-join folder "data/calls/b/c1"))
    (call-with-agent folder plugins
      (lambda (agent) (check-equal? '("a") (directory-list (path-join folder "data/calls")))))))

(test "a folder whose agent could not be opened is free for the next"
  (with-folder folder
    (made folder)
    (for-each
      (lambda (table)
        (with-database folder (lambda (c) (sqlite-execute-script c (format "ALTER TABLE ~a RENAME TO away" table))))
        (check-raises (lambda (c) (not (contains? (condition-text c) "another agent"))) (open-agent (path-join folder "data") plugins))
        (with-database folder (lambda (c) (sqlite-execute-script c (format "ALTER TABLE away RENAME TO ~a" table)))))
      '("meta" "session" "session"))
    (call-with-agent folder plugins (lambda (agent) (check-equal? 2 (length (list-sessions agent)))))))

(define (set-room! agent pages)
  (call-with-changes (storage (agent-store agent))
    (lambda (changes) (sqlite-value changes (format "PRAGMA max_page_count = ~a" pages)))))
(define plenty 1000000000)

(test "on a full disk a client is told, what was accepted stays, and the turn goes on when there is room"
  (with-folder folder
    (let* ([agent-box #f]
           [script (make-script '(("go" ((call "fill")) "end")))]
           [fill (tool "fill" (lambda (call) (set-room! agent-box 1) (done (make-string 30000 #\a))))])
      (parameterize ([console-error-port (open-output-string)])
        (call-with-agent folder (scripted-plugins script fill)
          (lambda (agent)
            (set! agent-box agent)
            (create-session! agent folder '() "s")
            (say agent "s" "a")
            (send! agent "s" "go")
            (eventually "the disk is full"
              (lambda () (contains? (or (get (session-state agent "s") "reason") "") "nothing can be saved")))
            (check-raises error? (send! agent "s" (make-string 30000 #\b)))
            (check-equal? 0 (vector-length (get (session-state agent "s") "queue")))
            (set-room! agent plenty)
            ;; That nothing can be saved is also something to wait for.
            (eventually "there is room" (lambda () (eq? 'idle (wait-until-idle agent "s" 1000))))
            (check-equal? "end" (last-reply agent "s"))
            (check-equal? 1 (count-of "tool-result" agent "s"))))))))

;; What is small still fits into a page that is there.
(define (large-request) (make-string 30000 #\r))

(define (call-on-full-disk lines begun? more procedure)
  (with-folder folder
    (parameterize ([console-error-port (open-output-string)])
      (let ([agent (open-agent (path-join folder "data") (apply scripted-plugins (make-script lines) more))])
        (create-session! agent folder '() "s")
        (send! agent "s" "go")
        (eventually "it began" (lambda () (begun? agent)))
        (set-room! agent 1)
        (procedure agent)))))

(test "on a full disk a cancel is refused, and ends the tools and the reply all the same"
  (let ([told #f])
    (call-on-full-disk '(("go" ((call "runs")) "end")) (lambda (agent) (pair? (bodies agent "s" "tool-started")))
      (list
        (tool "runs" (lambda (call) (intend! call '()) (let loop () (pause! 2) (unless told (loop))) (done "x")) #f
          (lambda (call data) (set! told #t))))
      (lambda (agent)
        (check-raises error? (cancel-turn! agent "s" #f (large-request)))
        (eventually "the tool is told" (lambda () told))
        (set-room! agent plenty)
        (eventually "there is room" (lambda () (eq? 'idle (wait-until-idle agent "s" 1000))))
        (check-equal? '("done") (outcomes agent "s"))
        (close-agent agent))))
  (let ([stopped #f])
    (call-on-full-disk `(("go" ((slowly 10000 5) (do ,(lambda () (set! stopped #t))))))
      (lambda (agent) (equal? "replying" (get (session-state agent "s") "reason"))) '()
      (lambda (agent)
        (pause! 50)
        (check-raises error? (cancel-turn! agent "s" #f (large-request)))
        (eventually "the reply is stopped" (lambda () stopped))
        (set-room! agent plenty)
        (eventually "there is room" (lambda () (eq? 'idle (wait-until-idle agent "s" 1000))))
        (close-agent agent)))))

(test "many sessions save at once, and one that is refused does not touch the others"
  (with-folder folder
    (call-with-agent folder plugins
      (lambda (agent)
        (let ([ids (map (lambda (i) (format "s~a" i)) (iota 12))] [left 12] [mutex (make-mutex)] [refusals 0])
          (for-each
            (lambda (id)
              (fork-thread
                (lambda ()
                  (create-session! agent folder '() id)
                  (for-each
                    (lambda (i)
                      (send! agent id (format "m~a" i))
                      (when (eq? 'out-of-date (call-refused (lambda () (answer! agent id "none" "x"))))
                        (with-mutex mutex (set! refusals (+ refusals 1)))))
                    (iota 10))
                  (with-mutex mutex (set! left (- left 1))))))
            ids)
          (eventually "all are sent" (lambda () (with-mutex mutex (= left 0))))
          (check-equal? 120 refusals)
          (for-each
            (lambda (id)
              (wait agent id)
              (check-equal? "ok m9" (last-reply agent id))
              (let ([all (records agent id)])
                (check-equal? (map add1 (iota (length all))) (map (lambda (r) (get r "n")) all))))
            ids))))))

;;; ---------------------------------------------------------------- files

(define (parts-of content) (let-values ([(parts files) (content->parts content)]) parts))

(test "images and documents are files beside the database, and come back as they were"
  (with-folder folder
    (let* ([data (path-join folder "data")] [pdf (string->utf8 "%PDF-1.4 and more")]
           [picture (make-image "image/png" (tiny-png 9))]
           [content (list (make-text "a") picture (make-document "application/pdf" pdf "b.pdf"))])
      (call-with-agent folder plugins
        (lambda (agent)
          (create-session! agent folder '() "s")
          (say agent "s" content content)
          ;; Each once, though they were sent twice.
          (check-equal? 2 (length (directory-list (path-join data "files"))))
          (let ([back (parts->content data (parts-of content))])
            (check-equal? "a" (text-content (car back)))
            (check-equal? (image-base64 picture) (image-base64 (cadr back)))
            (check-equal? '("b.pdf") (list (document-name (caddr back))))
            (check-equal? (document-base64 (caddr content)) (document-base64 (caddr back))))))
      ;; What was written for a record that was then not saved goes.
      (call-with-output-file (path-join data "files" "left") (lambda (out) (display "x" out)))
      (call-with-agent folder plugins (lambda (agent) (void)))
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
    (call-with-agent folder plugins
      (lambda (agent)
        (create-session! agent folder '() "s")
        (say agent "s" (list (make-image "image/png" (tiny-png 9))))))
    (move-database! (database folder) (aside))
    ;; Times are in seconds.
    (pause! 1100)
    (call-with-agent folder plugins
      (lambda (agent)
        (create-session! agent folder '() "new")
        (check-equal? 1 (kept))
        (create-session! agent folder '() "same")
        (say agent "same" (list (make-image "image/png" (tiny-png 9))))
        (delete-session! agent "same")))
    (call-with-agent folder plugins (lambda (agent) (void)))
    (check-equal? 1 (kept))
    (delete-file (database folder))
    (move-database! (aside) (database folder))
    (call-with-agent folder plugins (lambda (agent) (check-equal? "ok <image>" (string-append (last-reply agent "s") "<image>"))))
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
