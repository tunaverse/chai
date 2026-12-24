;;; Sessions made by calls, the list of sessions, settings, and watching.
(import (chezscheme) (test) (support) (scripted) (ai) (chai engine) (chai plugin)
  (only (chai engine system) pause! path-join monotonic-milliseconds) (only (chai engine registry) make-session))

(define-syntax with-script
  (syntax-rules ()
    [(_ (script engine session) lines (add ...) body ...)
     (let ([script (make-script lines)])
       (call-with-test-engine (scripted-plugins script add ...)
         (lambda (engine session) body ...)))]))

(define (helper . settings)
  (define (run call)
    (let ([child (create-child-session! call settings)])
      (send-message! child (call-argument call "task") '((request . "task")))
      (when (call-cancelled? call) (cancel-session! child))
      (let-values ([(reason why) (wait-for-session child)])
        (if (eq? reason 'done)
            (done (session-last-reply child))
            (failed (format "~a: ~a. ~a" reason why (session-last-reply child)))))))
  (tool "helper" (lambda (call) (create-child-session! call settings) (intend! call '()) (run call))
    (lambda (call data) (run call)) (lambda (call data) (cancel-session! (child-session call)))))

(define (spent engine s) (get (vector-ref (get (session-state engine s) "spent") 0) "output"))

(test "a call can have a session of its own, whose spending counts in this one"
  (with-script (script engine s) '(("go" ((call "helper" ("task" . "dig"))) "end") ("dig" "found")) ((helper))
    (say engine s "go")
    (check-equal? '(("helper" "done" "found")) (results engine s))
    (check-equal? 15 (spent engine s))
    (let ([children (filter (lambda (e) (get e "parent")) (list-sessions engine))])
      (check-equal? '("s") (map (lambda (e) (get e "parent")) children))
      (check-equal? 5 (spent engine (get (car children) "session"))))
    (delete-session! engine s)
    (check-equal? '() (list-sessions engine))))

(test "a child's failure and its reason reach the parent"
  (with-script (script engine s) '(("go" ((call "helper" ("task" . "dig"))) "end") ("dig" ((fail quota "no money" #f))))
    ((helper))
    (say engine s "go")
    (check-equal? '(("helper" "failed" "failed: no money. #f")) (results engine s))))

(test "sessions are nested only so deep, and bad settings start none"
  (with-script (script engine s) '(("go" ((call "helper" ("task" . "go"))) "end")) ((helper))
    (say engine s "go")
    (check-equal? "end" (last-reply engine s))
    (check-equal? 4 (length (list-sessions engine))))
  (with-script (script engine s) '(("go" ((call "helper" ("task" . "dig"))) "end")) ((helper '(provider . "nobody")))
    (say engine s "go")
    (check (contains? (caddr (car (results engine s))) "no provider named \"nobody\""))
    (check-equal? 1 (length (list-sessions engine)))))

(test "a cancel reaches the child, and the parent shows what its child waits for"
  (with-script (script engine s)
    '(("go" ((call "helper" ("task" . "dig"))) "end") ("dig" ((call "asker")) "found"))
    ((helper) (tool "asker" (lambda (call) (done (ask-user! call "Where?")))))
    (define (child) (let ([all (get (session-state engine s) "children")]) (and all (> (vector-length all) 0) (vector-ref all 0))))
    (send! engine s "go")
    (eventually "the child asks" (lambda () (equal? "question" (get (child) "reason"))))
    (check-equal? "Where?" (question-of (vector-ref (get (child) "requests") 0)))
    (let ([id (get (child) "session")])
      (cancel-turn! engine s)
      (wait engine s)
      (check-equal? '("cancelled") (outcomes engine s))
      (wait engine id)
      (check-equal? "cancelled" (get (last-body engine id "turn-ended") "reason")))))

(test "what a tool's cancel took back is told to who cancels the same turn"
  (with-script (script engine s) '(("bad" ((slowly 20 5) (fail quota "no" #f)))) ()
    (send! engine s "bad")
    (send! engine s "later")
    (check-equal? 'waiting (wait engine s))
    (cancel-session! (make-session engine s (current-directory)))
    (check-equal? 'idle (wait engine s))
    (check-equal? '("later") (map (lambda (m) (text-content (car m))) (cancel-turn! engine s 2)))))

(test "sessions are listed with the last active first, page by page"
  (with-script (script engine s) '() ()
    (let ([ids '("a" "b" "c")])
      (for-each (lambda (id) (create-session! engine (current-directory) '() id) (say engine id (string-append "Hello from " id))) ids)
      (change-settings! engine "a" '((name . "First")))
      ;; Times are in seconds, and those of one second go by id.
      (let* ([all (list-sessions engine)] [active (map (lambda (e) (get e "active")) all)])
        (check-equal? 4 (length all))
        (check-equal? active (sort > active))
        (let ([a (find (lambda (e) (equal? (get e "session") "a")) all)])
          (check-equal? '("First" "Hello from a") (list (get a "name") (get a "first"))))
        (let* ([one (list-sessions engine 3)] [two (list-sessions engine 3 (caddr one))])
          (check-equal? all (append one two)))))))

(test "a session at work is not deleted, and its files and folders go with it"
  (define-gate open! wait-at)
  (with-script (script engine s) '(("go" ((call "waits")) "end"))
    ((tool "waits" (lambda (call) (call-work-folder call) (wait-at) (done (make-string 50000 #\a)))))
    (send! engine s "go")
    (eventually "it runs" (lambda () (equal? "tools" (get (session-state engine s) "reason"))))
    (check-equal? 'working (call-refused (lambda () (delete-session! engine s))))
    (open!)
    (wait engine s)
    (let* ([work (get (last-body engine s "created") "folder")] [data (path-join (path-parent work) "data")])
      (define (kept) (directory-list (path-join data "files")))
      (check-equal? 1 (length (kept)))
      (let-values ([(fork messages) (fork-session! engine s)])
        (delete-session! engine s)
        (check-equal? 'no-session (call-refused (lambda () (send! engine s "x"))))
        (check-equal? 1 (length (kept)))
        (delete-session! engine fork)
        (check-equal? '() (kept))
        (delete-session! engine fork)))))

(test "what is wrong is refused when it is said"
  (with-script (script engine s) '() ()
    (define-syntax refused
      (syntax-rules () [(_ e) (check-raises assertion-violation? e)]))
    (refused (change-settings! engine s '((provider . "nobody"))))
    (refused (change-settings! engine s '((modell . "m"))))
    (refused (change-settings! engine s '((max-output . "many"))))
    (refused (change-settings! engine s '((steps . 0))))
    (refused (change-settings! engine s "x"))
    (refused (create-session! engine "relative"))
    (refused (create-session! engine (current-directory) '() "../x"))
    (check-raises error? (create-session! engine "/no/such/folder"))
    (refused (send! engine s 5))
    (refused (send! engine s "x" 'later))
    (refused (register-tool! (make-agent-tool "x" "" '() (lambda (call) (done "x")))))
    (refused (make-agent-tool "bad name" "" '() (lambda (call) (done "x"))))
    (refused (done 5))
    (refused (move! engine s 5))
    (check-equal? 'no-session (call-refused (lambda () (session-tree engine "none"))))
    (check-equal? 0 (count-of "settings" engine s))))

(test "an engine that cannot be opened as asked leaves the folder to the next"
  (let ([folder (new-folder)])
    (check-raises error?
      (open-engine folder (lambda () (set-default-settings! '((provider . "nobody"))))))
    (check-raises (lambda (c) (eq? c 'mine)) (open-engine folder (lambda () (raise 'mine))))
    (close-engine (open-engine folder void))
    (remove-folder folder)))

(test "what plugins in files define is their own"
  (let ([folder (new-folder)] [script (make-script '(("go" ((call "one") (call "two")) "end")))])
    (define (write-plugin name text)
      (let ([path (path-join folder (string-append name ".ss"))])
        (call-with-output-file path
          (lambda (out)
            (fprintf out "(define answer ~s)\n(register-tool! (make-agent-tool ~s \"\" '() (lambda (call) (done answer))))\n"
              text name)))
        path))
    (let ([one (write-plugin "one" "1")] [two (write-plugin "two" "2")])
      (call-with-engine folder
        (scripted-plugins script (lambda () (load-plugin one) (load-plugin two)))
        (lambda (engine)
          (let ([s (create-session! engine folder)])
            (say engine s "go")
            (check-equal? '("1" "2") (sort string<? (map caddr (results engine s))))))))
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
  (with-script (script engine s) '() ()
    (let-values ([(tell seen) (watcher)])
      (say engine s "a")
      (let ([stop! (watch-session engine s tell)])
        (say engine s "b")
        (let ([all (records engine s)])
          (eventually "all came" (lambda () (equal? all (seen 'record))))
          (check (for-all (lambda (state) (<= (get state "through") (length all))) (seen 'state)))
          (eventually "it is told of the end" (lambda () (equal? "idle" (get (last-state seen) "activity"))))
          (stop!)
          (say engine s "c")
          (pause! 60)
          (check-equal? all (seen 'record))
          (let-values ([(tell seen) (watcher)])
            (let* ([last (car (reverse all))]
                   [stop! (watch-session engine s tell (get last "n") (get last "id"))])
              (eventually "the rest came"
                (lambda () (equal? (list-tail (records engine s) (length all)) (seen 'record))))
              (stop!)))
          ;; Other records under the same numbers, as in a copy put back.
          (let-values ([(tell seen) (watcher)])
            (let ([stop! (watch-session engine s tell 3 "another")])
              (eventually "all came again" (lambda () (equal? (records engine s) (seen 'record))))
              (stop!))))))))

(test "who comes in the middle of a reply sees all of it, and a slow watcher holds nobody up"
  (with-script (script engine s) '(("go" ((slowly 60 5)))) ()
    (let-values ([(tell seen) (watcher)])
      (let ([stop-slow! (watch-session engine s (lambda (kind value) (pause! 5000)))])
        (send! engine s "go")
        (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
        (pause! 60)
        (let ([stop! (watch-session engine s tell)] [start (monotonic-milliseconds)])
          (wait engine s)
          (check (< (- (monotonic-milliseconds) start) 4000))
          (let* ([live (seen 'live)] [text (apply string-append (map (lambda (l) (get l "text")) live))])
            (check-equal? 0 (get (car live) "at"))
            (check (> (length live) 1))
            (check (contains? (last-reply engine s) text)))
          (stop!)
          (stop-slow!))))))

(test "who watches is told when the session is deleted"
  (with-script (script engine s) '() ()
    (let-values ([(tell seen) (watcher)])
      (watch-session engine s tell)
      (eventually "it is told" (lambda () (pair? (seen 'state))))
      (delete-session! engine s)
      (eventually "it is gone" (lambda () (equal? '("s") (seen 'deleted)))))))

(test "a folder is given by its whole path, and ~ does not begin one"
  (with-script (script engine s) '() ()
    (for-each
      (lambda (path)
        (check-raises assertion-violation? (create-session! engine path))
        (check-raises assertion-violation? (serve-engine! engine path))
        (check-raises assertion-violation? (open-engine path void)))
      '("~/x" "~" "x" ""))))

(define (serve-in-thread engine path limit)
  (let ([why #f])
    (fork-thread (lambda () (set! why (guard (c [#t c]) (serve-engine! engine path limit)))))
    (lambda () why)))

;;; ---------------------------------------------------------------- found again, and taken elsewhere

(define (found engine text) (map (lambda (e) (get e "session")) (list-sessions engine #f #f text)))

(test "sessions are found by their name, their folder and what was said"
  (with-script (script engine s) '(("ask" "the \"moon\" is 100% full_up")) ()
    (create-session! engine "/tmp" '((name . "On tides")) "t")
    (say engine s "ask")
    (say engine "t" "what of Größe?")
    (check-equal? '(("s") ("t") ("t") ("t") ("s") ("s") ("t") () () ())
      (map (lambda (text) (found engine text))
        '("\"MOON\" is" "TIDES" "/tmp" "Größe" "100%" "full_up" "of G" "full-up" "1%0" "parts")))
    (check-equal? 2 (length (found engine "")))))

(define slow
  (tool "slow"
    (lambda (call)
      (intend! call '())
      (call-background! call)
      (let loop () (if (call-cancelled? call) (failed "x") (begin (pause! 5) (loop)))))))

(test "a session is taken elsewhere with its records, and what was open there waits for the user"
  (with-script (script engine s) '(("one" ((call "slow")) "first") ("cut" ((slowly 1000 5)))) (slow)
    (say engine s "one")
    (let ([whole (records engine s)] [folder (new-folder)])
      (send! engine s "cut")
      (eventually "it replies" (lambda () (equal? "replying" (get (session-state engine s) "reason"))))
      (let ([open (records engine s)] [other (make-script '())])
        (call-with-engine folder (scripted-plugins other slow)
          (lambda (there)
            (import-session! there "i" whole)
            (check-equal? 'refused (call-refused (lambda () (import-session! there "i" whole))))
            (check-equal? 'refused (call-refused (lambda () (import-session! there "j" (cdr whole)))))
            (check-equal? 'refused (call-refused (lambda () (import-session! there "j" (list '(("n" . 1)))))))
            ;; Its work is not here.
            (eventually "the work ends" (lambda () (pair? (bodies there "i" "work-ended"))))
            (check-equal? "unknown" (get (last-body there "i" "work-ended") "outcome"))
            (check-equal? whole (list-head (records there "i") (length whole)))
            (check-equal? 'idle (wait there "i"))
            (say there "i" "next")
            (check-equal? '("one" (reply "" "slow")) (list-head (shown (car (script-requests other))) 2))
            (forget-requests! other)
            (import-session! there "j" open)
            (check-equal? 'waiting (wait there "j"))
            (check (contains? (get (session-state there "j") "reason") "imported"))
            (check-equal? '() (script-requests other))
            (continue! there "j")
            (check-equal? 'idle (wait there "j"))
            (check (member "cut" (shown (car (script-requests other))))))))
      (remove-folder folder))))

(define (imported n id parent type body)
  (append (list (cons "n" n) (cons "id" id)) (if parent (list (cons "parent" parent)) '())
    (list (cons "type" type) (cons "version" 1) (cons "unknown" "stop") (cons "time" 5) (cons "body" body))))

(test "records whose parents do not come before them are refused, and nobody waits for them"
  (with-script (script engine s) '() ()
    (define (data n id parent) (imported n id parent "plugin-data" '(("name" . "x") ("value" . 1))))
    (define (try! . records)
      (check-equal? 'refused
        (call-refused (lambda () (import-session! engine "i" (cons (imported 1 "a" #f "created" '(("folder" . "/tmp"))) records))))))
    (try! (data 2 "b" "c") (data 3 "c" "b") (imported 4 "d" "b" "moved" '(("from" . "a") ("waiting" . #()) ("running" . #()))))
    (try! (data 2 "b" "b"))
    (try! (data 2 "a" "a"))
    (say engine s "x")
    (check-equal? '("s") (map (lambda (e) (get e "session")) (list-sessions engine)))))

(test "an import brings no permissions: what was allowed there is asked again"
  (define calls '((call "echo" ("text" . "a")) (call "echo" ("text" . "b")) (call "echo" ("text" . "c"))))
  (let ([ran 0])
    (define (engine-with script procedure)
      (let ([folder (new-folder)])
        (call-with-engine folder
          (scripted-plugins script (tool "echo" (lambda (call) (set! ran (+ ran 1)) (done "x")))
            (hook 'call "asks"
              (lambda (call judged)
                (if (null? (session-answers (call-session call))) (ask "May it?" '((action . x) (resources "r") (patterns "*"))) #f))))
          (lambda (engine) (procedure engine (create-session! engine (work-folder-of folder) '() "s"))))
        (remove-folder folder)))
    (engine-with (make-script (list (list "go" calls "end")))
      (lambda (engine s)
        (send! engine s "go")
        (eventually "all ask" (lambda () (= 3 (vector-length (get (session-state engine s) "requests")))))
        (let* ([all (records engine s)] [asked (filter (lambda (r) (equal? (get r "type") "request")) all)] [n (length all)]
               [answered
                (append all
                  (list
                    (imported (+ n 1) "one" (get (car (reverse all)) "id") "answer"
                      `(("request" . ,(get (car asked) "id")) ("value" . "allow") ("scope" . "session")
                        ("allowed" . (("action" . "x") ("resources" . #("r")) ("patterns" . #("*")))) ("origin" . (("kind" . "user")))))
                    (imported (+ n 2) "two" "one" "answer"
                      `(("request" . ,(get (cadr asked) "id")) ("value" . "allow") ("scope" . "once") ("origin" . (("kind" . "user"))))) 
                    (imported (+ n 3) "three" "two" "request" '(("kind" . "trust") ("text" . "Fine?") ("resources" . #("/")) ("holds" . #t)))))])
          (import-session! engine "i" answered)
          (check-equal? 'waiting (wait engine "i"))
          (check (contains? (get (session-state engine "i") "reason") "imported"))
          (check-equal? 0 (vector-length (get (session-state engine "i") "requests")))
          (continue! engine "i")
          (eventually "all ask again" (lambda () (= 3 (vector-length (get (session-state engine "i") "requests")))))
          (check-equal? 0 ran)
          (vector-for-each (lambda (r) (answer! engine "i" (get r "id") 'allow)) (get (session-state engine "i") "requests"))
          (check-equal? 'idle (wait engine "i"))
          (check-equal? '("done" "done" "done") (outcomes engine "i"))
          ;; Calls that were asked about twice do not stand in the way of a
          ;; copy, or of going back to a place after them.
          (let-values ([(id messages) (fork-session! engine "i")])
            (check-equal? "ok more" (begin (say engine id "more") (last-reply engine id))))
          (say engine "i" "more")
          (move! engine "i" (said-id engine "i" "more"))
          (check-equal? 'idle (wait engine "i"))
          ;; One at rest forgets them too, and need not be told to go on.
          (let ([rested (records engine "i")])
            (import-session! engine "j" (append rested (list (imported (+ 1 (length rested)) "late" (get (session-state engine "i") "end") "request" '(("kind" . "trust") ("text" . "Fine?") ("holds" . #t))))))
            (check-equal? 'idle (wait engine "j"))
            (say engine "j" "x")
            (check-equal? "ok x" (last-reply engine "j"))))))))

(test "an import runs nothing that had begun, and asks no tool about it, whatever its records say"
  (let ([folder (new-folder)] [touched '()])
    (define (act name)
      (tool name (lambda (call) (set! touched (cons 'ran touched)) (done "x"))
        (lambda (call data) (set! touched (cons 'asked touched)) 'not-started)
        (lambda (call data) (set! touched (cons 'told touched)))))
    (define (use) ((scripted-plugins (make-script '()) (act "act") (act "maker"))))
    (define (begun n work call origin)
      (imported n work #f "work-begun"
        `(("work" . ,work) ("call" . ,call) ("tool" . "act") ("arguments" . (("text" . "a"))) ("origin" . (("kind" . ,origin))) ("end" . "starts-turn"))))
    (define (described name) `(("name" . ,name) ("description" . "") ("parameters" . (("type" . "object")))))
    (define (asked id name) `(("type" . "tool-call") ("id" . ,id) ("name" . ,name) ("arguments" . "{}")))
    (define records
      (list
        (imported 1 "a" #f "created" '(("folder" . "/tmp")))
        (begun 2 "act-1" "w1" "user") (begun 3 "act-2" "w2" "plugin")
        (imported 4 "s2" #f "work-started" '(("work" . "act-2") ("data" . (("x" . 1))) ("locks" . #("/tmp/f"))))
        (imported 5 "u" #f "user-message" '(("parts" . #((("type" . "text") ("text" . "go")))) ("mode" . "follow-up")))
        (imported 6 "o" "a" "context-opened" `(("why" . "start") ("sections" . #()) ("tools" . ,(vector (described "act") (described "maker")))))
        (imported 7 "m" "o" "model-started" '(("purpose" . "reply") ("takes" . #("u")) ("attempt" . 1) ("provider" . "scripted") ("model" . "m1")))
        (imported 8 "r" "m" "message"
          `(("asked" . "m")
            ("reply" . (("role" . "assistant") ("format" . "x") ("vendor" . "scripted") ("account" . "x") ("model" . "m1") ("served-model" . "m1")
              ("stop" . "tool-calls") ("parts" . ,(vector (asked "1" "act") (asked "2" "maker") (asked "3" "act")))))))
        (imported 9 "t1" "r" "tool-started" '(("call" . "cm_1") ("data" . (("x" . 1))) ("locks" . #())))
        (imported 10 "g1" "t1" "tool-result" '(("call" . "cm_1") ("name" . "act") ("outcome" . "running") ("parts" . #((("type" . "text") ("text" . "It goes on.")))) ("work" . "act-3")))
        (imported 11 "t2" "g1" "tool-started" '(("call" . "cm_2") ("data" . (("x" . 1))) ("locks" . #())))
        (imported 12 "t3" "t2" "tool-started" '(("call" . "cm_2.1") ("by" . "cm_2") ("name" . "act") ("arguments" . (("text" . "a"))) ("data" . 1) ("locks" . #())))
        (imported 13 "t4" "t3" "request" '(("call" . "cm_2.2") ("by" . "cm_2") ("name" . "act") ("arguments" . (("text" . "a"))) ("kind" . "approval") ("text" . "May it?")))
        (imported 14 "t5" "t4" "tool-started" '(("call" . "cm_3") ("data" . (("x" . 1))) ("locks" . #())))))
    (define (look engine)
      (check-equal? 'waiting (wait engine "i"))
      (check-equal? '() touched)
      (check-equal? '(("act-1" "cancelled") ("act-2" "unknown") ("act-3" "unknown"))
        (map (lambda (b) (list (get b "work") (get b "outcome"))) (bodies engine "i" "work-ended")))
      (check-equal? '(("cm_1" "running") ("cm_2.1" "unknown") ("cm_2.2" "not-run") ("cm_2" "unknown") ("cm_3" "unknown"))
        (map (lambda (b) (list (get b "call") (get b "outcome"))) (bodies engine "i" "tool-result"))))
    (call-with-engine folder use
      (lambda (engine)
        (import-session! engine "i" records)
        (check (contains? (get (session-state engine "i") "reason") "imported"))
        (look engine)))
    (call-with-engine folder use
      (lambda (engine)
        (look engine)
        (continue! engine "i")
        (check-equal? 'waiting (wait engine "i"))
        (continue! engine "i")
        (check-equal? 'idle (wait engine "i"))
        (check-equal? '() touched)))
    (remove-folder folder)))

(test "a copy of a subagent's session belongs to nobody, and stays when the original's parent is deleted"
  (with-script (script engine s) '(("go" ((call "helper" ("task" . "dig"))) "end") ("dig" "found")) ((helper))
    (say engine s "go")
    (let ([child (get (find (lambda (e) (get e "parent")) (list-sessions engine)) "session")])
      (import-session! engine "i" (records engine child))
      (delete-session! engine s)
      (check-equal? '(("i" #f)) (map (lambda (e) (list (get e "session") (get e "parent"))) (list-sessions engine)))
      (say engine "i" "x")
      (check-equal? "ok x" (last-reply engine "i")))))

(test "records that name another file than one of Chai's own are refused"
  (with-script (script engine s) '() ()
    (check-equal? 'refused
      (call-refused
        (lambda ()
          (import-session! engine "i"
            (list (imported 1 "a" #f "created" '(("folder" . "/tmp")))
              (imported 2 "b" #f "user-message" '(("parts" . #((("type" . "image") ("media-type" . "image/png") ("file" . "../sessions.db")))) ("mode" . "follow-up"))))))))
    (check-equal? '("s") (map (lambda (e) (get e "session")) (list-sessions engine)))))

(test "a listener hears that a session is opened"
  (let ([opened '()])
    (with-script (script engine s) '() ((listener 'session-opened "notes" (lambda (session body) (set! opened (cons (session-id session) opened)))))
      ((watch-session engine s void))
      (eventually "it is told" (lambda () (equal? '("s") opened))))))

(test "Chai stays while work goes on"
  (let ([folder (new-folder)])
    (define path (path-join folder "socket"))
    (call-with-engine folder (scripted-plugins (make-script '(("one" ((call "slow")) "first"))) slow)
      (lambda (engine)
        (create-session! engine folder '() "s")
        (say engine "s" "one")
        (let ([why (serve-in-thread engine path 100)])
          (pause! 1500)
          (check-equal? #f (why))
          (end-work! engine "s")
          (eventually "it ends" why)
          (check-equal? 'idle (why)))))
    (remove-folder folder)))

;;; ---------------------------------------------------------------- serving

(test "Chai answers at a socket until it has had nothing to do for long enough, or is closed"
  (let ([folder (new-folder)])
    (define path (path-join folder "s/socket"))
    (define (listening?) (file-exists? path))
    (call-with-engine folder (scripted-plugins (make-script '()))
      (lambda (engine)
        (let ([why (serve-in-thread engine path 200)])
          (eventually "it listens" listening?)
          (check-raises error? (serve-engine! engine path))
          (eventually "it ends" why)
          (check-equal? 'idle (why))
          (check (not (listening?))))
        (let ([why (serve-in-thread engine path #f)])
          (eventually "it listens again" listening?)
          (check-equal? #o600 (get-mode path))
          (close-engine engine 0)
          (eventually "it ends" why)
          (check-equal? 'closed (why)))
        (check-raises assertion-violation? (serve-engine! engine "socket"))))
    (remove-folder folder)))
