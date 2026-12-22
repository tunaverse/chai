;;; Sessions made by calls, the list of sessions, settings, and watching.
(import (chezscheme) (test) (support) (scripted) (ai) (agent) (agent plugin)
  (only (agent system) pause! path-join monotonic-milliseconds) (only (agent registry) make-session))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script agent session) lines (add ...) body ...)
     (let ([script (make-script lines)])
       (call-with-test-agent (scripted-plugins script add ...)
         (lambda (agent session) body ...)))]))

(define (helper . settings)
  (define (run call)
    (let ([child (create-child-session! call settings)])
      (send-message! child (call-argument call "task") "task")
      (when (call-cancelled? call) (cancel-session! child))
      (let-values ([(reason why) (wait-for-session child)])
        (if (eq? reason 'done)
            (done (session-last-reply child))
            (failed (format "~a: ~a. ~a" reason why (session-last-reply child)))))))
  (tool "helper" (lambda (call) (create-child-session! call settings) (intend! call '()) (run call))
    (lambda (call data) (run call)) (lambda (call data) (cancel-session! (child-session call)))))

(define (spent agent s) (get (vector-ref (get (session-state agent s) "spent") 0) "output"))

(test "a call can have a session of its own, whose spending counts in this one"
  (with-script (script agent s) '(("go" ((call "helper" ("task" . "dig"))) "end") ("dig" "found")) ((helper))
    (say agent s "go")
    (check-equal? '(("helper" "done" "found")) (results agent s))
    (check-equal? 15 (spent agent s))
    (let ([children (filter (lambda (e) (get e "parent")) (list-sessions agent))])
      (check-equal? '("s") (map (lambda (e) (get e "parent")) children))
      (check-equal? 5 (spent agent (get (car children) "session"))))
    (delete-session! agent s)
    (check-equal? '() (list-sessions agent))))

(test "a child's failure and its reason reach the parent"
  (with-script (script agent s) '(("go" ((call "helper" ("task" . "dig"))) "end") ("dig" ((fail quota "no money" #f))))
    ((helper))
    (say agent s "go")
    (check-equal? '(("helper" "failed" "failed: no money. #f")) (results agent s))))

(test "sessions are nested only so deep, and bad settings start none"
  (with-script (script agent s) '(("go" ((call "helper" ("task" . "go"))) "end")) ((helper))
    (say agent s "go")
    (check-equal? "end" (last-reply agent s))
    (check-equal? 4 (length (list-sessions agent))))
  (with-script (script agent s) '(("go" ((call "helper" ("task" . "dig"))) "end")) ((helper '(provider . "nobody")))
    (say agent s "go")
    (check (contains? (caddr (car (results agent s))) "no provider named \"nobody\""))
    (check-equal? 1 (length (list-sessions agent)))))

(test "a cancel reaches the child, and the parent shows what its child waits for"
  (with-script (script agent s)
    '(("go" ((call "helper" ("task" . "dig"))) "end") ("dig" ((call "asker")) "found"))
    ((helper) (tool "asker" (lambda (call) (done (ask-user! call "Where?")))))
    (define (child) (let ([all (get (session-state agent s) "children")]) (and all (> (vector-length all) 0) (vector-ref all 0))))
    (send! agent s "go")
    (eventually "the child asks" (lambda () (equal? "question" (get (child) "reason"))))
    (check-equal? "Where?" (get (vector-ref (get (child) "requests") 0) "question"))
    (let ([id (get (child) "session")])
      (cancel-turn! agent s)
      (wait agent s)
      (check-equal? '("cancelled") (outcomes agent s))
      (wait agent id)
      (check-equal? "cancelled" (get (last-body agent id "turn-ended") "reason")))))

(test "what a tool's cancel took back is told to who cancels the same turn"
  (with-script (script agent s) '(("bad" ((slowly 20 5) (fail quota "no" #f)))) ()
    (send! agent s "bad")
    (send! agent s "later")
    (check-equal? 'waiting (wait agent s))
    (cancel-session! (make-session agent s (current-directory)))
    (check-equal? 'idle (wait agent s))
    (check-equal? '("later") (map (lambda (m) (text-content (car m))) (cancel-turn! agent s 2)))))

(test "sessions are listed with the last active first, page by page"
  (with-script (script agent s) '() ()
    (let ([ids '("a" "b" "c")])
      (for-each (lambda (id) (create-session! agent (current-directory) '() id) (say agent id (string-append "Hello from " id))) ids)
      (change-settings! agent "a" '((name . "First")))
      ;; Times are in seconds, and those of one second go by id.
      (let* ([all (list-sessions agent)] [active (map (lambda (e) (get e "active")) all)])
        (check-equal? 4 (length all))
        (check-equal? active (sort > active))
        (let ([a (find (lambda (e) (equal? (get e "session") "a")) all)])
          (check-equal? '("First" "Hello from a") (list (get a "name") (get a "first"))))
        (let* ([one (list-sessions agent 3)] [two (list-sessions agent 3 (caddr one))])
          (check-equal? all (append one two)))))))

(test "a session at work is not deleted, and its files and folders go with it"
  (define-gate open! wait-at)
  (with-script (script agent s) '(("go" ((call "waits")) "end"))
    ((tool "waits" (lambda (call) (call-work-folder call) (wait-at) (done (make-string 50000 #\a)))))
    (send! agent s "go")
    (eventually "it runs" (lambda () (equal? "tools" (get (session-state agent s) "reason"))))
    (check-equal? 'working (call-refused (lambda () (delete-session! agent s))))
    (open!)
    (wait agent s)
    (let* ([work (get (last-body agent s "created") "folder")] [data (path-join (path-parent work) "data")])
      (define (kept) (directory-list (path-join data "files")))
      (check-equal? 1 (length (kept)))
      (let-values ([(fork messages) (fork-session! agent s)])
        (delete-session! agent s)
        (check-equal? 'no-session (call-refused (lambda () (send! agent s "x"))))
        (check-equal? 1 (length (kept)))
        (delete-session! agent fork)
        (check-equal? '() (kept))
        (delete-session! agent fork)))))

(test "what is wrong is refused when it is said"
  (with-script (script agent s) '() ()
    (define-syntax refused
      (syntax-rules () [(_ e) (check-raises assertion-violation? e)]))
    (refused (change-settings! agent s '((provider . "nobody"))))
    (refused (change-settings! agent s '((modell . "m"))))
    (refused (change-settings! agent s '((max-output . "many"))))
    (refused (change-settings! agent s '((step-limit . 0))))
    (refused (change-settings! agent s "x"))
    (refused (create-session! agent "relative"))
    (refused (create-session! agent (current-directory) '() "../x"))
    (check-raises error? (create-session! agent "/no/such/folder"))
    (refused (send! agent s 5))
    (refused (send! agent s "x" 'later))
    (refused (register-tool! (make-agent-tool "x" "" '() (lambda (call) (done "x")))))
    (refused (make-agent-tool "bad name" "" '() (lambda (call) (done "x"))))
    (refused (done 5))
    (refused (move! agent s 5))
    (check-equal? 'no-session (call-refused (lambda () (session-tree agent "none"))))
    (check-equal? 0 (count-of "settings" agent s))))

(test "an agent that cannot be opened as asked is not opened"
  (let ([folder (new-folder)])
    (check-raises error?
      (open-agent folder (lambda () (set-default-settings! '((provider . "nobody"))))))
    (check-raises (lambda (c) (eq? c 'mine)) (open-agent folder (lambda () (raise 'mine))))
    (check (not (file-exists? (path-join folder "sessions.db"))))
    (remove-folder folder)))

(test "plugins in files have names of their own, and replace what came before"
  (let ([folder (new-folder)] [script (make-script '(("go" ((call "one") (call "two")) "end")))])
    (define (write-plugin name text)
      (let ([path (path-join folder (string-append name ".ss"))])
        (call-with-output-file path
          (lambda (out)
            (fprintf out "(define answer ~s)\n(register-tool! (make-agent-tool ~s \"\" '() (lambda (call) (done answer))))\n"
              text name)))
        path))
    (let ([one (write-plugin "one" "1")] [two (write-plugin "two" "2")])
      (call-with-agent folder
        (scripted-plugins script (tool "one" (lambda (call) (done "0"))) (lambda () (load-plugin one) (load-plugin two)))
        (lambda (agent)
          (let ([s (create-session! agent folder)])
            (say agent s "go")
            (check-equal? '("1" "2") (sort string<? (map caddr (results agent s))))))))
    (remove-folder folder)))

;;; ---------------------------------------------------------------- watching

(define (watcher)
  (let ([mutex (make-mutex)] [news '()])
    (values
      (lambda (kind value) (with-mutex mutex (set! news (cons (cons kind value) news))))
      (lambda (kind)
        (with-mutex mutex (map cdr (filter (lambda (n) (eq? (car n) kind)) (reverse news))))))))

(define (last-state seen) (let ([all (seen 'state)]) (and (pair? all) (car (reverse all)))))

(test "who watches gets each record once, then what comes, and only what is missing on return"
  (with-script (script agent s) '() ()
    (let-values ([(tell seen) (watcher)])
      (say agent s "a")
      (let ([stop! (watch-session agent s tell)])
        (say agent s "b")
        (let ([all (records agent s)])
          (eventually "all came" (lambda () (equal? all (seen 'record))))
          (check (for-all (lambda (state) (<= (get state "through") (length all))) (seen 'state)))
          (eventually "it is told of the end" (lambda () (equal? "idle" (get (last-state seen) "activity"))))
          (stop!)
          (say agent s "c")
          (pause! 60)
          (check-equal? all (seen 'record))
          (let-values ([(tell seen) (watcher)])
            (let* ([last (car (reverse all))]
                   [stop! (watch-session agent s tell (get last "n") (get last "id"))])
              (eventually "the rest came"
                (lambda () (equal? (list-tail (records agent s) (length all)) (seen 'record))))
              (stop!)))
          ;; Other records under the same numbers, as in a copy put back.
          (let-values ([(tell seen) (watcher)])
            (let ([stop! (watch-session agent s tell 3 "another")])
              (eventually "all came again" (lambda () (equal? (records agent s) (seen 'record))))
              (stop!))))))))

(test "who comes in the middle of a reply sees all of it, and a slow watcher holds nobody up"
  (with-script (script agent s) '(("go" ((slowly 60 5)))) ()
    (let-values ([(tell seen) (watcher)])
      (let ([stop-slow! (watch-session agent s (lambda (kind value) (pause! 5000)))])
        (send! agent s "go")
        (eventually "it replies" (lambda () (equal? "replying" (get (session-state agent s) "reason"))))
        (pause! 60)
        (let ([stop! (watch-session agent s tell)] [start (monotonic-milliseconds)])
          (wait agent s)
          (check (< (- (monotonic-milliseconds) start) 4000))
          (let* ([live (seen 'live)] [text (apply string-append (map (lambda (l) (get l "text")) live))])
            (check-equal? 0 (get (car live) "at"))
            (check (> (length live) 1))
            (check (contains? (last-reply agent s) text)))
          (stop!)
          (stop-slow!))))))

(test "who watches is told when the session is deleted"
  (with-script (script agent s) '() ()
    (let-values ([(tell seen) (watcher)])
      (watch-session agent s tell)
      (eventually "it is told" (lambda () (pair? (seen 'state))))
      (delete-session! agent s)
      (eventually "it is gone" (lambda () (equal? '("s") (seen 'deleted)))))))

(test "a folder is given by its whole path, and ~ does not begin one"
  (with-script (script agent s) '() ()
    (for-each
      (lambda (path)
        (check-raises assertion-violation? (create-session! agent path))
        (check-raises assertion-violation? (serve-agent! agent path))
        (check-raises assertion-violation? (open-agent path void)))
      '("~/x" "~" "x" ""))))

;;; ---------------------------------------------------------------- serving

(define (serve-in-thread agent path limit)
  (let ([why #f])
    (fork-thread (lambda () (set! why (guard (c [#t c]) (serve-agent! agent path limit)))))
    (lambda () why)))

(test "an agent answers at a socket until it has had nothing to do for long enough, or is closed"
  (let ([folder (new-folder)])
    (define path (path-join folder "s/socket"))
    (define (listening?) (file-exists? path))
    (call-with-agent folder (scripted-plugins (make-script '()))
      (lambda (agent)
        (let ([why (serve-in-thread agent path 200)])
          (eventually "it listens" listening?)
          (check-raises error? (serve-agent! agent path))
          (eventually "it ends" why)
          (check-equal? 'idle (why))
          (check (not (listening?))))
        (let ([why (serve-in-thread agent path #f)])
          (eventually "it listens again" listening?)
          (check-equal? #o600 (get-mode path))
          (close-agent agent 0)
          (eventually "it ends" why)
          (check-equal? 'closed (why)))
        (check-raises assertion-violation? (serve-agent! agent "socket"))))
    (remove-folder folder)))
