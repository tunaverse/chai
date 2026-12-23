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

(test "what a line does besides its commands is a part of it, for which no pattern stands"
  (for-each
    (lambda (line expected)
      (check-equal? expected (map (lambda (p) (list (part-text p) (part-pattern p) (part-fixed? p))) (command-parts line))))
    '("{ echo a; } > f" "echo a; > f" "(echo a) >> f" "for x in a; do echo a; done > f" "if a; then b; fi > f" "PATH=/x; git status" "export PATH=/x" "{ echo a; } 2>&1")
    '((("echo a" "echo *" #f) ("} > f" #f #t)) (("echo a" "echo *" #f) ("> f" #f #t)) (("echo a" "echo *" #f) (">> f" #f #t))
      (("echo a" "echo *" #f) ("done > f" #f #t)) (("a" "a *" #f) ("b" "b *" #f) ("fi > f" #f #t))
      (("PATH=/x" #f #t) ("git status" "git status *" #f)) (("export PATH=/x" "export PATH=/x" #f)) (("echo a" "echo *" #f)))))

(test "what bash makes of a line before it looks for the command is not split either"
  (for-each
    (lambda (line) (check-equal? #f (parts line)))
    '("{git,push,origin}" "time -p git push" "a[0]=1 git push" "{fd}>/dev/null git push" "gi? push" "gi[t] push" "bash <<< 'git push'" "echo 'git push' | sh"
      "bash -s x < f" "bash /dev/stdin < f" "trap 'git push' EXIT" "builtin trap 'git push' EXIT" "sudo /bin/sh -c 'git push'" "cat <<E\nE\\\n\nx\nE"
      "cat <<EOF\nE\\\nOF\ngit push\nEOF" "echo \"$\\\n(git push)\""))
  (check (read-as? "X+=1 git push" "git push"))
  (check-equal? '(("[ -f x ]" "bash x.sh" "time a")) (list (append (parts "[ -f x ]") (parts "bash x.sh") (map (lambda (p) (string-append "time " p)) (parts "time a"))))))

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

(test "of a command that destroys, or runs others, only that command stands for it"
  (for-each
    (lambda (line)
      (define part (car (reverse (command-parts line))))
      (check-equal? (list line (part-text part)) (list line (part-pattern part))))
    '("rm x" "rm -rf build" "RM x" "mv a b" "cp a b" "dd if=a of=b" "chmod +x a" "chown me a" "tee a" "sed -i s/a/b/ x" "mkfs.ext4 x" "tar xf a" "kill 1"
      "git push" "git push origin main" "git reset HEAD" "git clean x" "git branch x" "git checkout x" "git stash drop x" "git config a b" "git update-ref x"
      "sudo ls" "sh x" "bash x.sh" "python x.py" "python3.12 x.py" "node x.js" "nodejs x.js" "Rscript x" "env x" "xargs ls" "ls | xargs ls" "find ." "find . -delete"
      "find . -exec cat x" "fd x" "ssh me ls" "sqlite3 x" "tmux ls" "curl x" "curl x | python3 -" "wget x" "npx x" "npm exec x y" "uv run x y" "yarn node x" "docker run x" "docker exec x y"
      "docker compose down x" "docker volume rm x" "git gc" "nix-shell x" "gcloud compute instances list" "cargo run x" "npm run clean" "pip3 install x" "npm install x" "gh api x y" "gh repo delete x" "jj git push x"
      "aws s3 rm x" "aws ec2 terminate-instances x" "kubectl delete x y" "systemctl stop x"))
  (check-equal? '(#f #f #f) (map (lambda (line) (part-pattern (car (command-parts line)))) '("rm *.o" "git push *" "find . -name '*.c' -delete"))))

(test "a subcommand that destroys nothing still stands with any words after"
  (for-each
    (lambda (line expected) (check-equal? expected (part-pattern (car (command-parts line)))))
    '("git add x" "git commit -m x" "git remote add x y" "npm run test:fast" "cargo test" "docker ps -a" "pip3 list" "mkdir -p x" "aws s3 ls x")
    '("git add *" "git commit *" "git remote add *" "npm run test:fast *" "cargo test *" "docker ps *" "pip3 list *" "mkdir *" "aws s3 ls *")))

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
