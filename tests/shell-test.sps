;;; How a command line is split, and what the head of a Markdown file says.
(import (chezscheme) (test) (support) (chai shell) (chai front-matter))

(define (parts text) (let ([parts (command-parts text)]) (and parts (map part-text parts))))
(define (read-as? text reading) (exists (lambda (p) (member reading (part-readings p))) (or (command-parts text) '())))

(test "a line is split into the commands that it runs"
  (for-each
    (lambda (line expected) (check-equal? expected (parts line)))
    '("git status" "cd x && git push" "a | b |& c; d & e || f" "a\nb  # git push\nc" "echo 'a; b' \"c && d\" e\\;f"
      "(cd x; git push)" "if a; then git push; else b; fi" "for f in *; do rm \"$f\"; done" "while a; do { b; }; done"
      "a 2>&1 | b >&2" "cat <<'EOF' > f\n$(git push)\nEOF\nls" "cat <<-X\n\ta; b\n\tX\nls" "a \\\n  b" "X=1" "# nothing" "! a")
    '(("git status") ("cd x" "git push") ("a" "b" "c" "d" "e" "f") ("a" "b" "c") ("echo 'a; b' \"c && d\" e\\;f")
      ("cd x" "git push") ("a" "git push" "b") ("rm \"$f\"") ("a" "b")
      ("a 2>&1" "b >&2") ("cat <<'EOF' > f" "ls") ("cat <<-X" "ls") ("a \\\n  b") ("X=1") ("# nothing") ("a"))))

(test "a line that only bash itself could read is not split"
  (for-each
    (lambda (line) (check-equal? #f (parts line)))
    '("echo $(git push)" "echo `git push`" "echo \"$(git push)\"" "eval git push" "bash -c 'git push'" "sudo sh -c 'git push'" "$X push"
      "diff <(a) <(b)" "case x in y) a;; esac" "[[ a && b ]]" "((x))" "echo 'open" "cat <<X\n$(git push)\nX" "cat <<X\nno end"
      "a=(1 2)" "f() { a; }" ". ./x" "echo $'a'" "find . | xargs sh")))

(test "a command is also read without what stands before it"
  (for-each
    (lambda (line) (check (read-as? line "git push")))
    '("git  push" "X=1 git push" "/usr/bin/git push" "git 'push'" "timeout 5 git push" "sudo -u me git push" "find . -exec git push" "\"git\" push"
      "git push 2> /dev/null" "nohup /usr/bin/git push &"))
  (check (not (read-as? "echo git push" "git push"))))

(test "what stands for commands like it is as narrow as the command makes it"
  (for-each
    (lambda (line expected) (check-equal? expected (part-pattern (car (command-parts line)))))
    '("git status -s" "ls -la" "npm run build --fast" "git -C x status" "python x.py" "timeout 5 rm x" "X=1 make" "./run x" "npm run" "python *.py"
      "echo x > f" "echo x > /dev/null" "echo x 2>&1" "gh pr list")
    '("git status *" "ls *" "npm run build *" "git -C x status" "python x.py" "timeout 5 rm x" "X=1 make" "./run x" "npm run" #f
      #f "echo *" "echo *" "gh pr list *")))

;;; ---------------------------------------------------------------- the head

(define (head . lines)
  (let-values ([(head body) (split-front-matter (apply string-append "---\n" (append (map (lambda (l) (string-append l "\n")) lines) '("---\nThe text.\n\n"))))])
    (check-equal? "The text." body)
    (named-entries head (lambda (n line) (error #f (format "line ~a" n))))))
(define (values-of . lines) (map (lambda (e) (cons (car e) (entry-value (cdr e)))) (apply head lines)))

(test "the head's values are text, numbers, lists and maps, on one line or over several"
  (check-equal?
    '(("description" . "Reviews: all of it") ("model" . #("a/b" "c")) ("effort" . "high") ("steps" . 12) ("cost" . 0.5)
      ("rules" ("edit" . "deny") ("bash git push*" . "deny")) ("subagents" . #()) ("hidden" . #t))
    (values-of "description: Reviews: all of it   # not this" "model: [a/b, 'c']   # of the provider" "" "effort: \"high\"" "steps: 12" "cost: 0.5"
      "# a note" "rules: { edit: deny, \"bash git push*\": deny }" "subagents: []" "hidden: true"))
  (check-equal?
    '(("tools" . #("read" "bash")) ("rules" ("edit" . "deny") ("bash git push*" . "ask") ("a: \"b\"\n" . "allow")) ("description" . "one two") ("x" . "1\n2"))
    (values-of "tools:" "  - read" "  - \"bash\"" "rules:" "  edit: deny" "  # why" "  bash git push*: ask" "  \"a: \\\"b\\\"\\n\": allow" "description: >" "  one" "  two" "x: |" "  1" "  2"))
  (check-equal? '(("tools" . #("read"))) (values-of "tools:" "- read")))

(test "what cannot be read is told of with its line"
  (for-each
    (lambda (lines) (check-raises (lambda (c) (contains? (condition-message c) "line 3")) (apply values-of "a: b" lines)))
    '(("tools: [a, b") ("rules: { a }") ("x: \"open") ("x: [a] b") ("no value here"))))

(test "a value can also be taken as text, whatever is in it"
  (check-equal? '("[a, b" "it's \"so\"")
    (map (lambda (e) (entry-text (cdr e))) (head "a: [a, b" "b: \"it's \"so\"\""))))
