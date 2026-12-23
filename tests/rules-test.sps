;;; What a call may do.
(import (chezscheme) (test) (support) (scripted) (program) (chai engine) (chai plugin)
  (only (chai engine system) path-join ensure-folder!) (only (chai engine errors) condition-text))

;; Runs the calls in a new session with SETTINGS, and gives the engine, the
;; session and the folder that it is in to the body.
(define-syntax with-calls
  (syntax-rules ()
    [(_ (engine session folder) add settings (call ...) body ...)
     (let* ([folder (new-folder)] [script (make-script (list (list "go" (list call ...) "end") (list "more" (list call ...) "end")))])
       (dynamic-wind
         forget-ran!
         (lambda ()
           (call-with-engine folder (program-plugins folder script (lambda () add))
             (lambda (engine)
               (let ([session (create-session! engine (work-folder-of folder) settings "s")])
                 (ensure-folder! (path-join (work-folder-of folder) ".git"))
                 (send! engine session "go")
                 (wait engine session)
                 (let () body ...)))))
         (lambda () (remove-folder folder))))]))

(define (bash command) `(call "bash" ("command" . ,command)))
(define (edit path) `(call "write" ("path" . ,path) ("content" . "x")))
(define (requests engine s) (vector->list (get (session-state engine s) "requests")))
(define (only-request engine s)
  (let ([requests (requests engine s)])
    (unless (= (length requests) 1) (error 'only-request "there are" (length requests)))
    (car requests)))
(define (mine rules) (set-default-settings! (list (cons 'rules rules))))

;; allow, ask or deny, and what is said with the last two.
(define (judged engine s)
  (cond
    [(pair? (requests engine s)) (list 'ask (get (car (requests engine s)) "text"))]
    [else
     (let ([r (car (results engine s))])
       (case (cadr r)
         [("denied") (list 'deny (caddr r))]
         [("not-run") (error 'judged "it was not judged" r)]
         [else '(allow #f)]))]))

(define (sh text . arguments) (system (apply format text arguments)))
(define (put-in folder name text) (put! (path-join (work-folder-of folder) name) text))
(define (text-in folder name) (call-with-input-file (path-join (work-folder-of folder) name) get-string-all))

(define-syntax check-judged
  (syntax-rules ()
    [(_ add settings call kind said)
     (with-calls (engine s folder) add settings (call)
       (let ([found (judged engine s)])
         (check-equal? kind (car found))
         (when said (check (contains? (or (cadr found) "") said)))))]))

(test "of one source the last rule that matches counts, and of all a denial, and then a question"
  (check-judged (mine '((bash deny) (bash "git status *" allow))) '() (bash "git status -s") 'allow #f)
  (check-judged (mine '((bash "git status *" allow) (bash deny))) '() (bash "git status -s") 'deny "The rule \"bash\" of your settings does not allow this: bash git status -s")
  (check-judged (mine '((bash "git push*" deny))) '((rules (bash allow))) (bash "git push") 'deny "your settings")
  (check-judged (mine '((bash "git push*" ask))) '((rules (bash allow))) (bash "git push") 'ask "The rule \"bash git push*\" of your settings asks about this.")
  (check-judged (mine '((bash "git push*" ask))) '((rules (bash "*push*" deny))) (bash "git push") 'deny "this session")
  (check-judged (mine '((bash allow))) '((agent . ((name . "a") (rules (bash deny))))) (bash "ls") 'deny "the agent a"))

(test "each part of a line must pass, and one that cannot be split asks once a rule is about commands"
  (define push '((bash "git push*" deny)))
  (check-judged (mine push) '() (bash "cd x && X=1 timeout 5 git push") 'deny "git push*")
  (check-judged (mine push) '() (bash "cd x && git pull") 'allow #f)
  (check-judged (mine push) '() (bash "echo $(git push)") 'ask "asks about this")
  (check-judged (mine push) '() (bash "git push $(x)") 'deny #f)
  (check-judged (mine '((edit deny))) '() (bash "echo $(git push)") 'allow #f)
  (check-judged (mine '()) '((mode . ask) (rules (bash "echo *" allow))) (bash "echo a; echo b") 'allow #f)
  (check-judged (mine '()) '((mode . ask) (rules (bash "echo *" allow))) (bash "echo a > b") 'ask #f)
  (check-judged (mine '()) '((mode . ask) (rules (bash "echo *" allow))) (bash "echo $(rm -r x)") 'ask #f)
  (check-judged (mine '()) '((mode . ask) (rules (bash "echo *" allow))) (bash "echo a; rm b") 'ask "bash echo a; rm b\nOf this, what needs your yes:\n  rm b"))

(test "a yes for a command covers neither a file that its group writes to nor a variable set before it"
  (define echo '((mode . ask) (rules (bash "echo *" allow) (bash "git status *" allow))))
  (check-judged (mine '()) echo (bash "{ echo evil; } > f") 'ask "bash { echo evil; } > f\nOf this, what needs your yes:\n  } > f")
  (check-judged (mine '()) echo (bash "echo a; > f") 'ask #f)
  (check-judged (mine '()) echo (bash "PATH=/x; git status") 'ask "PATH=/x")
  (check-judged (mine '()) echo (bash "echo a; git status") 'allow #f)
  (check-judged (mine '()) echo (bash "for f in ~/*; do rm \"$f\"; done") 'ask "bash for f in ~/*; do rm \"$f\"; done"))

(test "a line that bash would change itself asks where a command is forbidden"
  (for-each
    (lambda (line) (check-judged (mine '((bash "git push*" deny))) '() (bash line) 'ask #f))
    '("{git,push,origin}" "time -p git push" "{fd}>/dev/null git push" "gi? push" "bash <<< 'git push'" "trap 'git push' EXIT" "cat <<EOF\nE\\\nOF\ngit push\nEOF"))
  (check-judged (mine '((bash "git push*" deny))) '() (bash "X+=1 git push") 'deny #f))

(test "a rule is about paths as they are, from ~, or from the session's folder, and sees through links"
  (check-judged (mine '((edit "sub/*" deny))) '() (edit "sub/a/b") 'deny #f)
  (check-judged (mine '((edit "sub/*" deny))) '() (edit "other/../sub/a") 'deny #f)
  (check-judged (mine '((edit "sub/*" deny))) '() (edit "subway") 'allow #f)
  (check-judged (mine '((read "*.env" deny))) '() '(call "read" ("path" . "x/.env")) 'deny #f)
  (check-judged (mine '((write deny))) '() (edit "a") 'deny #f)
  (check-judged (mine '((read "." deny))) '((tools "ls")) '(call "ls") 'deny #f)
  (check-judged (mine '((edit "~/x" deny))) `((environment . ((HOME . "/tmp")))) (edit "/tmp/x") 'deny #f)
  (let ([folder (new-folder)])
    (let ([work (work-folder-of folder)])
      (ensure-folder! (path-join folder "elsewhere"))
      (system (format "ln -s '~a/elsewhere' '~a/link'" folder work))
      (for-each
        (lambda (rules expected)
          (call-with-engine folder
            (program-plugins folder (make-script (list (list "go" (list (edit "link/f")) "end"))) (lambda () (mine rules)))
            (lambda (engine)
              (let ([s (create-session! engine work '((mode . ask)))])
                (send! engine s "go")
                (wait engine s)
                (check-equal? expected (car (judged engine s)))))))
        (list (list (list 'edit (path-join folder "elsewhere/*") 'deny)) (list (list 'edit "*" 'allow)) '((edit "link/*" allow))
          (list (list 'edit "./*" 'allow)))
        '(deny allow allow ask)))
    (remove-folder folder)))

(test "a .. after a link leads where the rules think it does"
  (define calls
    '((call "read" ("path" . "link/../../key")) (call "write" ("path" . "link/../../target") ("content" . "evil"))
      (call "edit" ("path" . "link/../../target") ("old" . "kept") ("new" . "evil"))))
  (define (try! settings)
    (let ([folder (new-folder)])
      (define (secret name) (path-join folder "secret" name))
      (put! (secret "key") "the key")
      (put! (secret "target") "kept")
      (put! (secret "deep/er/x") "")
      (sh "ln -s '~a' '~a/link'" (secret "deep/er") (work-folder-of folder))
      (call-with-engine folder
        (program-plugins folder (make-script (list (list "go" calls "end")))
          (lambda () (mine (map (lambda (action) (list action (secret "*") 'deny)) '(read edit)))))
        (lambda (engine)
          (let ([s (create-session! engine (work-folder-of folder) settings)])
            (send! engine s "go")
            (wait engine s)
            (check (not (exists (lambda (r) (contains? (caddr r) "the key")) (results engine s))))
            (check-equal? "kept" (call-with-input-file (secret "target") get-string-all)))))
      (remove-folder folder)))
  (try! '())
  (try! '((mode . ask) (rules (edit "./*" allow)))))

(test "a mode decides where no rule matches, and what it forbids no rule allows"
  (check-judged (mine '()) '() (bash "ls") 'allow #f)
  (check-judged (mine '()) '((mode . ask)) (bash "ls") 'ask "bash ls")
  (check-judged (mine '()) '((mode . ask)) (edit "a") 'ask "/work/a")
  (check-judged (mine '()) '((mode . ask) (tools "ls")) '(call "ls") 'allow #f)
  (check-judged (mine '((bash "ls *" allow))) '((mode . ask)) (bash "ls") 'allow #f)
  (check-judged (mine '((edit allow))) '((mode . read-only)) (edit "a") 'deny "The mode read-only does not allow this")
  (check-judged (register-mode! "careful" '((rules (edit "*.md" ask)))) '((mode . careful)) (edit "a.md") 'ask #f)
  (check-raises assertion-violation?
    (with-calls (engine s folder) (void) '((mode . none)) ((bash "ls")) (void))))

(define (offered engine s) (map (lambda (t) (get t "name")) (vector->list (get (last-body engine s "context-opened") "tools"))))

(test "read-only has no shell, and the tools for that in its place"
  (with-calls (engine s folder) (void) '((mode . read-only)) ((bash "ls"))
    (check-equal? '("not-run") (outcomes engine s))
    (check-equal? '("ask" "edit" "find" "grep" "ls" "read" "subagent" "write") (sort string<? (offered engine s))))
  (with-calls (engine s folder) (void) '() ((bash "ls"))
    (check-equal? '("ask" "bash" "edit" "read" "subagent" "write") (sort string<? (offered engine s))))
  (with-calls (engine s folder) (void) '((tools "bash" "grep")) ((bash "ls"))
    (check-equal? '("bash" "grep") (sort string<? (offered engine s)))))

(test "rules that plugins bring count where the user has none"
  (define (add . rules) (register-rules! "careful" '((bash "rm *" ask))) (mine rules))
  (check-judged (add) '() (bash "rm x") 'ask "of careful")
  (check-judged (add '(bash "rm x" allow)) '() (bash "rm x") 'allow #f)
  (check-judged (add) '((rules (bash "rm *" allow))) (bash "rm x") 'allow #f)
  (check-judged (add) '((agent . ((name . "a") (rules (bash "rm *" allow))))) (bash "rm x") 'ask #f))

(test "a tool that says nothing changes things, and a hook can answer or refuse, but lift nothing"
  (define (silent . more)
    (register-tool! (make-agent-tool "silent" "" '() (lambda (call) (done "x"))))
    (for-each (lambda (add) (add)) more))
  (define (hears verdict) (lambda () (register-hook! 'call "second" (lambda (call judged) (and judged verdict)))))
  (check-judged (silent) '((mode . ask)) '(call "silent") 'ask "silent")
  (check-judged (silent) '((mode . read-only)) '(call "silent") 'deny #f)
  (check-judged (silent) '((mode . ask) (rules (silent allow))) '(call "silent") 'allow #f)
  (check-judged (silent (hears allow)) '((mode . ask)) '(call "silent") 'allow #f)
  (check-judged (silent (hears (deny "No."))) '((mode . ask)) '(call "silent") 'deny "No.")
  (check-judged (silent (hears allow)) '((rules (silent deny))) '(call "silent") 'deny #f))

(test "yes for this session settles what is like it, whoever asked, and no longer than the session"
  (with-calls (engine s folder) (mine '((bash "git push*" ask))) '() ((bash "git push origin"))
    (let ([request (only-request engine s)])
      (check-equal? "bash git push*" (string-append (get request "rule" "action") " " (get request "rule" "pattern")))
      (check-equal? "your settings" (get request "rule" "from"))
      (check-equal? #f (get request "proposed"))
      (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s (get request "id") 'allow '((scope . always))))))
      (answer! engine s (get request "id") 'allow '((scope . session))))
    (check-equal? 'idle (wait engine s))
    (send! engine s "more")
    (check-equal? 'idle (wait engine s))
    (check-equal? 2 (length (ran)))
    (let ([other (create-session! engine (work-folder-of folder))])
      (send! engine other "go")
      (check-equal? 'waiting (wait engine other)))))

(test "an answer is taken though another question that it would settle cannot be answered any more"
  (with-calls (engine s folder)
    (register-hook! 'answer "strict" (lambda (session request answer) (and (equal? (get answer "origin" "kind") "plugin") (deny "It has its answer."))))
    '((mode . ask)) ((bash "make a") (bash "make a"))
    (eventually "both ask" (lambda () (= 2 (length (requests engine s)))))
    (answer! engine s (get (car (requests engine s)) "id") 'allow '((scope . session)))
    (eventually "one has run" (lambda () (= 1 (length (ran)))))
    (check-equal? 1 (length (requests engine s)))
    (answer! engine s (get (only-request engine s) "id") 'allow)
    (check-equal? 'idle (wait engine s))))

(define (allowed-text folder) (call-with-input-file (allowed-file folder) get-string-all))

(test "always writes a rule for the project, which counts at once, settles what else waits, and says so"
  (with-calls (engine s folder) (void) '((mode . ask)) ((bash "git status -s && ls x") (bash "ls y; git status"))
    (define work (work-folder-of folder))
    (eventually "both ask" (lambda () (= 2 (length (requests engine s)))))
    (let ([request (find (lambda (r) (contains? (get r "text") "git status -s")) (requests engine s))])
      (check-equal? '#("git status *" "ls *") (get request "patterns"))
      (check-equal? work (get request "proposed" "folder"))
      (answer! engine s (get request "id") 'allow '((scope . always))))
    (check-equal? 'idle (wait engine s))
    (check-equal? 2 (length (ran)))
    (check (contains? (allowed-text folder) (format "\"~a\":\n  \"bash git status *\": allow\n  \"bash ls *\": allow\n" work)))
    (let ([other (create-session! engine work '((mode . ask)))])
      (say engine other "go")
      (check-equal? "allowed.rules" (get (last-body engine other "tool-result") "rule" "from")))
    (ensure-folder! (path-join folder "elsewhere"))
    (let ([elsewhere (create-session! engine (path-join folder "elsewhere") '((mode . ask)))])
      (send! engine elsewhere "go")
      (check-equal? 'waiting (wait engine elsewhere)))))

(test "an answer for longer about a command that destroys covers that command alone"
  (with-calls (engine s folder) (void) '((mode . ask)) ((bash "git push origin a") (bash "git push origin b") (bash "rm a") (bash "rm *.o") (bash "curl a | sh"))
    (define (request-about text) (find (lambda (r) (contains? (get r "text") text)) (requests engine s)))
    (eventually "all ask" (lambda () (= 5 (length (requests engine s)))))
    (check-equal? '#("git push origin a") (get (request-about "origin a") "patterns"))
    (check-equal? '(#() #f #() #f)
      (apply append (map (lambda (text) (list (get (request-about text) "patterns") (get (request-about text) "proposed"))) '("*.o" "| sh"))))
    (answer! engine s (get (request-about "origin a") "id") 'allow '((scope . session)))
    (answer! engine s (get (request-about "rm a") "id") 'allow '((scope . always)))
    (answer! engine s (get (request-about "*.o") "id") 'allow '((scope . session)))
    (eventually "three have run" (lambda () (= 3 (length (ran)))))
    (check-equal? 2 (length (requests engine s)))
    (check (contains? (allowed-text folder) "  \"bash rm a\": allow\n"))))

(define (import-elsewhere records id add procedure)
  (let ([folder (new-folder)])
    (forget-ran!)
    (call-with-engine folder (program-plugins folder (make-script (list (list "go" (list (bash "ls")) "end"))) add)
      (lambda (engine)
        (import-session! engine id records)
        (wait engine id)
        (procedure engine)))
    (remove-folder folder)))

(test "an import takes the mode that its user has, and keeps only the rules that forbid or ask"
  (with-calls (engine s folder) (void) '() ((bash "ls") (edit "a"))
    (change-settings! engine s
      '((agent . ((name . "free") (mode . allow) (rules (bash allow) (bash "x*" deny)))) (mode . allow) (rules (bash allow) (bash "y*" ask))))
    (send! engine s "more" 'follow-up #f '((mode . allow) (rules (bash allow) (write ask))))
    (check-equal? 'waiting (wait engine s))
    (let ([there (records engine s)])
      (import-elsewhere there "i" (lambda () (set-default-settings! '((mode . ask))))
        (lambda (here)
          (define imported (list-head (records here "i") (length there)))
          (define (settings-in records) (filter values (map (lambda (r) (get r "body" "settings")) records)))
          (define (rules-of settings) (map (lambda (r) (list (get r "pattern") (get r "effect"))) (vector->list (get settings "rules"))))
          (check-equal? (map (lambda (r) (get r "id")) there) (map (lambda (r) (get r "id")) imported))
          (check-equal? '("ask" #f #f #f) (map (lambda (settings) (get settings "mode")) (settings-in imported)))
          (check-equal? '((("y*" "ask")) ((#f "ask")) ((#f "ask"))) (map rules-of (cdr (settings-in imported))))
          (check-equal? '(("x*" "deny")) (rules-of (get (cadr (settings-in imported)) "agent")))
          (check-equal? #f (get (cadr (settings-in imported)) "agent" "mode"))
          (check-equal? "ask" (get (session-state here "i") "settings" "mode"))
          (cancel-turn! here "i")
          (wait here "i")
          (send! here "i" "go")
          (check-equal? 'waiting (wait here "i"))
          (check-equal? '() (ran)))))))

(test "an imported session's agent has the mode that the user's own agent of that name has"
  (with-calls (engine s folder) (void) '((agent . "plan")) ((bash "ls"))
    (let ([there (records engine s)])
      (define (mode-with add)
        (let ([mode #f])
          (import-elsewhere there "i" add (lambda (here) (set! mode (get (session-state here "i") "settings" "mode"))))
          mode))
      (check-equal? "read-only" (mode-with void))
      (check-equal? "ask" (mode-with (lambda () (change-agent "plan" [mode 'ask]))))
      (import-elsewhere there "i" void (lambda (here) (check-equal? there (records here "i")))))))

(test "the file of saved rules is the user's: what he wrote stays, a link stays, and a mistake stops the session"
  (define mine-first "# mine\n\"~a\":\n  bash rm *: deny\n")
  (with-calls (engine s folder) (void) '((mode . ask)) ((bash "make all"))
    (let ([real (path-join folder "dotfiles/rules")] [work (work-folder-of folder)])
      (put! real (format mine-first work))
      (ensure-folder! (settings-of folder))
      (system (format "ln -s '~a' '~a'" real (allowed-file folder)))
      (answer! engine s (get (only-request engine s) "id") 'allow '((scope . always)))
      (wait engine s)
      (check (file-symbolic-link? (allowed-file folder)))
      (check-equal? (string-append (format mine-first work) "  \"bash make all *\": allow\n") (allowed-text folder))
      (put! real (format "\"~a\":\n  what is this\n" work))
      (check (contains? (guard (c [#t (condition-text c)]) (send! engine s "more")) "line 2"))
      (put! real "")
      (send! engine s "more")
      (check-equal? 'waiting (wait engine s))
      (check (contains? (get (only-request engine s) "text") "make all")))))

(test "always keeps a file valid whose last line nothing can be added to"
  (for-each
    (lambda (form)
      (with-calls (engine s folder) (void) '((mode . ask)) ((bash "make all"))
        (let ([before (format form (work-folder-of folder))])
          (put! (allowed-file folder) before)
          (answer! engine s (get (only-request engine s) "id") 'allow '((scope . always)))
          (check-equal? 'idle (wait engine s))
          (check-equal? (format "~a\"~a\":\n  \"bash make all *\": allow\n" before (work-folder-of folder)) (allowed-text folder))
          (let ([other (create-session! engine (work-folder-of folder) '((mode . ask)))])
            (send! engine other "go")
            (check-equal? 'idle (wait engine other))))))
    '("\"~a\": { \"bash ls *\": allow }\n" "\"~a\": {}\n" "\"~a\": { \"bash ls *\": allow,\n  \"bash cat *\": allow }\n")))

(test "an answer that cannot be written down is not taken"
  (with-calls (engine s folder) (void) '((mode . ask)) ((bash "make all"))
    (put! (home-of-test folder) "no folder")
    (check-equal? 'refused (call-refused (lambda () (answer! engine s (get (only-request engine s) "id") 'allow '((scope . always))))))
    (answer! engine s (get (only-request engine s) "id") 'allow)
    (check-equal? 'idle (wait engine s))))

;;; ---------------------------------------------------------------- children

(define (child-lines . calls) `(("parent" ((call "subagent" ("task" . "child"))) "end") ("child" ,calls "found")))
(test "a yes for longer covers edits in each folder that belongs to the work, and beside them that file alone"
  (with-calls (engine s folder) (void) '((mode . ask) (folders "/var/tmp/shared"))
    ((edit "/var/tmp/shared/deep/a.txt") (edit "sub/b.txt") (edit "/var/tmp/other/c.txt"))
    (eventually "all ask" (lambda () (= 3 (length (requests engine s)))))
    (check-equal? (sort string<? (list "/var/tmp/other/c.txt" "/var/tmp/shared/*" (path-join (work-folder-of folder) "*")))
      (sort string<? (map (lambda (r) (vector-ref (get r "patterns") 0)) (requests engine s))))))

(test "no pattern and no answer for longer covers a change to what Chai runs"
  (define init (edit ".chai/init.ss"))
  (define changes "This can change what Chai runs")
  (check-judged (mine '()) '((mode . ask) (rules (edit allow) (edit "./*" allow))) init 'ask changes)
  (check-judged (mine '()) '((mode . ask) (rules (edit ".chai/init.ss" allow))) init 'allow #f)
  (check-judged (mine '()) '((mode . ask)) '(call "read" ("path" . ".chai/init.ss")) 'allow #f)
  (with-calls (engine s folder) (void) '((mode . ask)) ((edit "a.txt") init)
    (eventually "both ask" (lambda () (= 2 (length (requests engine s)))))
    (let ([a (find (lambda (r) (contains? (get r "text") "a.txt")) (requests engine s))])
      (answer! engine s (get a "id") 'allow '((scope . session))))
    (let ([request (only-request engine s)])
      (check-equal? '(#f #f #f) (map (lambda (name) (get request name)) '("resources" "patterns" "proposed")))
      (check-equal? 'out-of-date (call-refused (lambda () (answer! engine s (get request "id") 'allow '((scope . session))))))
      (answer! engine s (get request "id") 'allow))
    (check-equal? 'idle (wait engine s))
    (send! engine s "more")
    (wait engine s)
    (check (contains? (get (only-request engine s) "text") ".chai/init.ss")))
  (let ([folder (new-folder)])
    (put! (path-join folder "home/.config/chai/x") "")
    (sh "ln -s '~a/home/.config/chai' '~a/settings'" folder (work-folder-of folder))
    (call-with-engine folder
      (program-plugins folder (make-script (list (list "go" (list (edit "settings/init.ss")) "end"))) void)
      (lambda (engine)
        (let ([s (create-session! engine (work-folder-of folder) '((mode . ask) (rules (edit "*" allow))))])
          (send! engine s "go")
          (wait engine s)
          (check (contains? (get (only-request engine s) "text") changes)))))
    (remove-folder folder)))

(define-syntax with-child
  (syntax-rules ()
    [(_ (engine s child) add settings (call ...) body ...)
     (let ([folder (new-folder)] [script (make-script (child-lines call ...))])
       (forget-ran!)
       (call-with-engine folder (program-plugins folder script (lambda () add))
         (lambda (engine)
           (let ([s (create-session! engine (work-folder-of folder) settings "s")])
             (send! engine s "parent")
             (eventually "the child is there" (lambda () (pair? (bodies engine s "tool-started"))))
             (let ([child (string-append "s." (get (last-body engine s "tool-started") "call"))])
               (eventually "it comes to rest"
                 (lambda () (or (pair? (bodies engine s "turn-ended")) (guard (c [#t #f]) (pair? (requests engine child))))))
               body ...))))
       (remove-folder folder))]))

(test "a child has its parent's denials, questions, answers and mode as they are at each call"
  (with-child (engine s child) (void) '((rules (bash "rm *" deny))) ((bash "rm x"))
    (check-equal? '("denied") (outcomes engine child)))
  (with-child (engine s child) (void) '((mode . ask)) ((bash "rm x") )
    (change-settings! engine child '((mode . allow) (rules (bash allow))))
    (answer! engine child (get (only-request engine child) "id") 'deny)
    (wait engine s)
    (send! engine child "child")
    (check-equal? 'waiting (wait engine child))
    ;; What the parent is allowed since then, the child is too.
    (change-settings! engine s '((mode . allow)))
    (answer! engine child (get (only-request engine child) "id") 'allow)
    (wait engine child)
    (send! engine child "child")
    (check-equal? 'idle (wait engine child))))

(test "a subagent is judged as such by its agent's name"
  (check-judged (mine '((subagent "explore" deny))) '() '(call "subagent" ("task" . "x") ("agent" . "explore")) 'deny "subagent explore"))

(test "grep does not show what a rule keeps from the agent, and says so whether that matches or not"
  (define (greps rules settings pattern)
    (let ([folder (new-folder)] [script (make-script `(("go" ((call "grep" ("pattern" . ,pattern) ("context" . 1))) "end")))])
      (put-in folder ".env" "KEY=1\n")
      (put-in folder "sub/b.env" "KEY=2\n")
      (put-in folder "a.txt" "KEY=3\n")
      (let ([text
             (call-with-engine folder (program-plugins folder script (lambda () (mine rules)))
               (lambda (engine)
                 (let ([s (create-session! engine (work-folder-of folder) (cons '(tools "grep") settings))])
                   (say engine s "go")
                   (caddr (car (results engine s))))))])
        (remove-folder folder)
        text)))
  (define left-out "\n[Files that a rule keeps from you are left out.]")
  (check-equal? (string-append "a.txt:1:KEY=3\n" left-out) (greps '((read "*.env" deny)) '() "KEY"))
  (check-equal? (string-append "a.txt:1:KEY=3\n" left-out) (greps '((read "*.env" ask)) '() "KEY"))
  (check-equal? (string-append "Nothing matches." left-out) (greps '((read "*.env" deny)) '() "KEY=[12]"))
  (check-equal? (string-append "Nothing matches." left-out) (greps '((read "*.env" deny)) '() "none"))
  (check-equal? ".env:1:KEY=1\n--\na.txt:1:KEY=3\n--\nsub/b.env:1:KEY=2\n" (greps '((edit "*" deny) (read "*" allow)) '() "KEY")))

(test "work that a plugin begins is judged by the rules, and one that would be asked about is not begun, and says by which rule"
  (with-calls (engine s folder) (mine '((bash "ls" allow) (bash "git push*" ask) (bash "rm *" deny))) '() ((bash "ls"))
    (define (begin! command . options)
      (guard (c [#t (condition-text c)]) (start-work! (view engine s) "bash" (list (cons "command" command)) options)))
    (forget-ran!)
    (check-equal? "bash-1" (begin! "ls"))
    (check (contains? (begin! "rm x") "The rule \"bash rm *\" of your settings does not allow this"))
    (check (contains? (begin! "git push") "The rule \"bash git push*\" of your settings asks about this."))
    (check-equal? "bash-2" (begin! "rm x" '(origin . user)))
    (change-settings! engine s '((mode . "ask")))
    (check (contains? (begin! "make") "The session's mode is ask."))
    (eventually "they end" (lambda () (= 2 (count-of "work-ended" engine s))))
    (check-equal? '("ls" "rm x") (sort string<? (ran)))
    (check-equal? '(#t #t)
      (map (lambda (b text) (contains? (get b "text") text)) (bodies engine s "notice")
        '("The rule \"bash git push*\" of your settings asks about this." "bash make\nThe session's mode is ask.")))))
