;;; What a line for bash would run, as far as reading it can tell.
(library (chai shell)
  (export command-parts part-text part-readings part-fixed? part-pattern)
  (import (chezscheme))

  ;; readings: the ways to read the command for a rule that forbids it or asks
  ;; about it, the text first. fixed?: whether it does more than its words
  ;; say, as writing to a file does, or setting a variable such as PATH for
  ;; what follows, so that a pattern which lets other words through does not
  ;; stand for it. pattern: what stands for commands like it, or #f.
  (define-record-type part (nongenerative) (sealed #t) (fields text readings fixed? pattern))

  ;; Tokens: (word RAW PLAIN START END), (end-of-command START END),
  ;; (redirect OPERATOR START END). GIVE-UP is called for what only bash
  ;; itself could read.
  (define (tokens text give-up)
    (define n (string-length text))
    (define (at i) (and (< i n) (string-ref text i)))
    (define (looking-at? i word)
      (let ([end (+ i (string-length word))]) (and (<= end n) (string=? (substring text i end) word))))
    (define (first-of words i) (find (lambda (word) (looking-at? i word)) words))
    ;; A word from I on: its plain text, and where it ends.
    (define (word-from i)
      (let loop ([i i] [plain '()] [quoted? #f])
        (define c (at i))
        (define (done) (values (list->string (reverse plain)) i quoted?))
        (cond
          [(not c) (done)]
          [(memv c '(#\space #\tab #\newline #\; #\& #\| #\< #\> #\) )) (done)]
          [(memv c '(#\( #\`)) (give-up)]
          [(and (char=? c #\$) (memv (at (+ i 1)) '(#\( #\' #\"))) (give-up)]
          [(char=? c #\\)
           (cond
             [(not (at (+ i 1))) (give-up)]
             [(char=? (at (+ i 1)) #\newline) (loop (+ i 2) plain quoted?)]
             [else (loop (+ i 2) (cons (at (+ i 1)) plain) #t)])]
          [(char=? c #\')
           (let quoted ([i (+ i 1)] [plain plain])
             (cond
               [(not (at i)) (give-up)]
               [(char=? (at i) #\') (loop (+ i 1) plain #t)]
               [else (quoted (+ i 1) (cons (at i) plain))]))]
          [(char=? c #\")
           (let quoted ([i (+ i 1)] [plain plain])
             (define c (at i))
             (cond
               ;; Bash takes a \ and the newline after it out first, so what
               ;; follows can belong to the $.
               [(or (not c) (char=? c #\`) (and (char=? c #\$) (memv (at (+ i 1)) '(#\( #\\)))) (give-up)]
               [(char=? c #\") (loop (+ i 1) plain #t)]
               [(and (char=? c #\\) (memv (at (+ i 1)) '(#\$ #\` #\" #\\ #\newline)))
                (quoted (+ i 2) (if (char=? (at (+ i 1)) #\newline) plain (cons (at (+ i 1)) plain)))]
               [else (quoted (+ i 1) (cons c plain))]))]
          [else (loop (+ i 1) (cons c plain) quoted?)])))
    (define (line-end i) (let loop ([i i]) (if (or (not (at i)) (char=? (at i) #\newline)) i (loop (+ i 1)))))
    (define (continued? line)
      (let ([n (string-length line)]) (and (> n 0) (char=? (string-ref line (- n 1)) #\\))))
    (define (without-tabs line)
      (if (and (> (string-length line) 0) (char=? (string-ref line 0) #\tab))
          (without-tabs (substring line 1 (string-length line)))
          line))
    ;; Where the text after a here-document's last line begins. HERE is its
    ;; (END QUOTED? TABS?).
    (define (after-document i here)
      (define-values (end quoted? tabs?) (apply values here))
      (let loop ([i i])
        (unless (at i) (give-up))
        (let* ([to (line-end i)] [line (substring text i to)]
               [line (if tabs? (without-tabs line) line)])
          (cond
            [(string=? line end) (min n (+ to 1))]
            ;; Bash joins it with the next, which can make the end or hide it.
            [(and (not quoted?) (continued? line)) (give-up)]
            [(and (not quoted?)
                  (let loop ([j i]) (and (< j to) (or (char=? (at j) #\`) (looking-at? j "$(") (loop (+ j 1))))))
             (give-up)]
            [else (loop (+ to 1))]))))
    (let loop ([i 0] [found '()] [documents '()])
      (define c (at i))
      (define (end-of-command size) (loop (+ i size) (cons (list 'end-of-command i (+ i size)) found) documents))
      (cond
        [(not c) (if (null? documents) (reverse found) (give-up))]
        [(memv c '(#\space #\tab)) (loop (+ i 1) found documents)]
        [(looking-at? i "\\\n") (loop (+ i 2) found documents)]
        [(char=? c #\#) (loop (line-end i) found documents)]
        [(char=? c #\newline)
         (loop (fold-left after-document (+ i 1) (reverse documents)) (cons (list 'end-of-command i (+ i 1)) found) '())]
        [(or (looking-at? i "((") (looking-at? i "<(") (looking-at? i ">(")) (give-up)]
        [(first-of '("&>>" "&>" "<<<" "<<-" "<<" ">>" ">&" "<&" ">|" "<>" "<" ">") i)
         => (lambda (operator)
              (let ([after (+ i (string-length operator))])
                (if (member operator '("<<" "<<-"))
                    (let*-values ([(from) (let skip ([j after]) (if (memv (at j) '(#\space #\tab)) (skip (+ j 1)) j))]
                                  [(end to quoted?) (word-from from)])
                      (when (string=? end "") (give-up))
                      (loop to (cons (list 'redirect "<<" i to) found)
                        (cons (list end quoted? (string=? operator "<<-")) documents)))
                    (loop after (cons (list 'redirect operator i after) found) documents))))]
        [(first-of '("&&" "||" "|&" ";;" "&" "|" ";" "(" ")") i) => (lambda (o) (end-of-command (string-length o)))]
        [else
         (let-values ([(plain to quoted?) (word-from i)])
           (loop to (cons (list 'word (substring text i to) plain i to) found) documents))])))

  (define (raw t) (cadr t))
  (define (plain t) (caddr t))
  (define (word? t) (eq? (car t) 'word))
  (define (end-of t) (car (last-pair t)))
  (define (start-of t) (cadr (reverse t)))

  ;; What bash reads as its own where a command could stand.
  (define before-a-command '("if" "then" "elif" "else" "while" "until" "do" "!" "{" "time"))
  (define no-command '("done" "fi" "}" "for" "select"))
  (define not-read '("case" "esac" "function" "coproc" "[[" "eval" "source" "." "trap" "alias"))
  (define shells '("sh" "bash" "zsh" "dash" "ksh" "fish"))
  ;; What changes how later commands run.
  (define declarers '("export" "declare" "typeset" "readonly"))
  ;; What runs the command that its arguments hold.
  (define runners
    '("command" "builtin" "exec" "nohup" "nice" "ionice" "timeout" "stdbuf" "setsid" "sudo" "doas" "env" "xargs" "find"
      "time" "watch" "strace"))
  ;; What runs whatever it is given, so nothing less than the whole says what
  ;; it does.
  (define interpreters '("python" "python3" "node" "ruby" "perl" "php" "lua" "deno" "bun" "awk" "ssh" "npx" "bunx"))
  ;; Whose first argument, or first two, say what is done.
  (define with-one-word
    '("apt" "apt-get" "brew" "bundle" "cargo" "cmake" "composer" "docker" "gem" "git" "go" "gradle" "helm" "jj" "kubectl" "make" "mvn"
      "nix" "npm" "pip" "pnpm" "podman" "poetry" "rustup" "swift" "systemctl" "terraform" "tmux" "uv" "yarn"))
  (define with-two-words
    '("aws" "az" "gcloud" "gh" "npm run" "pnpm run" "yarn run" "docker compose" "git config" "git remote" "git stash" "git worktree"
      "npm exec" "pnpm exec" "uv run" "nix develop" "nix run"))

  (define (assignment? word)
    (let ([n (string-length word)])
      (let loop ([i 0])
        (and (< i n)
             (let ([c (string-ref word i)])
               (cond
                 [(char=? c #\=) (> i 0)]
                 [(char=? c #\+) (and (> i 0) (< (+ i 1) n) (char=? (string-ref word (+ i 1)) #\=))]
                 [(or (char-alphabetic? c) (char=? c #\_) (and (> i 0) (char-numeric? c))) (loop (+ i 1))]
                 [else #f]))))))

  (define (joined words)
    (if (null? words) "" (fold-left (lambda (a b) (string-append a " " b)) (car words) (cdr words))))
  (define (has? text . characters) (exists (lambda (c) (memv c characters)) (string->list text)))

  ;; The name of a program without the folder it is in.
  (define (named words) (cons (path-last (car words)) (cdr words)))

  (define (pattern-for text words)
    (define exact (and (not (has? text #\*)) text))
    (define (plain? word) (not (or (string=? word "") (char=? (string-ref word 0) #\-) (has? word #\* #\$ #\space #\~ #\{))))
    (define (prefix n)
      (if (and (>= (length words) n) (for-all plain? (list-head words n)))
          (string-append (joined (list-head words n)) " *")
          exact))
    (cond
      [(or (assignment? (car words)) (has? (car words) #\/) (member (car words) (append shells runners interpreters declarers))) exact]
      [(or (member (car words) with-two-words)
           (and (pair? (cdr words)) (member (joined (list-head words 2)) with-two-words)))
       (prefix 3)]
      [(member (car words) with-one-word) (prefix 2)]
      [else (prefix 1)]))

  (define (runner? words) (member (path-last (car words)) runners))
  (define (starts-with? word start)
    (let ([n (string-length start)]) (and (>= (string-length word) n) (string=? (substring word 0 n) start))))
  (define (option? word) (starts-with? word "-"))
  ;; A shell that runs text, as sh -c does, or whatever it is sent, as it does
  ;; without the name of a file.
  (define (runs-text? words)
    (define (names-a-file? word) (not (or (option? word) (starts-with? word "/dev/"))))
    (and (member (path-last (car words)) shells)
         (or (exists (lambda (word) (and (option? word) (or (has? word #\c) (and (has? word #\s) (not (starts-with? word "--")))))) (cdr words))
             (not (exists names-a-file? (cdr words))))))
  ;; Whether bash makes other words of it before it looks for the command.
  (define (expanded? word) (and (not (string=? word "[")) (has? word #\$ #\* #\? #\[ #\{)))
  (define (runs-what-it-is-told? word) (member (path-last word) (append '("eval" "source" "trap") shells)))

  ;; TOKENS are those of one command, and WRITES? whether it writes to a file
  ;; by a redirection. #f when it does nothing.
  (define (command->part text all writes? give-up)
    (define (reserved? t words) (and (string=? (raw t) (plain t)) (member (raw t) words)))
    (define (text-of tokens) (substring text (start-of (car tokens)) (end-of (car (last-pair tokens)))))
    (define (only-itself said) (make-part said (list said) #t #f))
    ;; The redirection of a group, or one with no command.
    (define (none) (and writes? (only-itself (text-of all))))
    (let loop ([tokens all])
      (cond
        [(null? tokens) (none)]
        [(not (word? (car tokens))) (loop (cdr tokens))]
        [(reserved? (car tokens) '("time"))
         (when (and (pair? (cdr tokens)) (word? (cadr tokens)) (option? (plain (cadr tokens)))) (give-up))
         (loop (cdr tokens))]
        [(reserved? (car tokens) before-a-command) (loop (cdr tokens))]
        [(reserved? (car tokens) no-command) (none)]
        [else
         (let* ([words (map plain (filter word? tokens))]
                [run (memp (lambda (w) (not (assignment? w))) words)]
                [said (text-of tokens)])
           (cond
             [(not run) (only-itself said)]
             [(or (member (car run) not-read) (expanded? (car run)) (runs-text? run)
                  (and (runner? run) (exists runs-what-it-is-told? (cdr run))))
              (give-up)]
             [else
              (make-part said
                (append (list said (joined words) (joined run) (joined (named run)))
                  (if (runner? run)
                      (let suffixes ([rest (cdr run)])
                        (if (null? rest) '() (cons (joined (named rest)) (suffixes (cdr rest)))))
                      '()))
                writes? (if writes? #f (pattern-for said words)))]))])))

  ;; The commands that TEXT runs, or #f when it cannot be split into them.
  ;; Text that runs none is one part.
  (define (command-parts text)
    (call/cc
      (lambda (return)
        (define (give-up) (return #f))
        (define (write? operator target)
          (and (has? operator #\>)
               (not (member target '("/dev/null" "/dev/stdout" "/dev/stderr" "/dev/tty")))
               (not (and (string=? operator ">&") (for-all (lambda (c) (or (char-numeric? c) (char=? c #\-))) (string->list target))))))
        (let loop ([rest (tokens text give-up)] [command '()] [writes? #f] [parts '()])
          (define (ended)
            (let ([part (command->part text (reverse command) writes? give-up)]) (if part (cons part parts) parts)))
          (cond
            [(null? rest)
             (let ([parts (reverse (ended))])
               (if (null? parts) (list (make-part text (list text) #t #f)) parts))]
            [(eq? (caar rest) 'end-of-command) (loop (cdr rest) '() #f (ended))]
            [(eq? (caar rest) 'redirect)
             (let* ([after (cdr rest)] [target (and (pair? after) (word? (car after)) (not (string=? (cadar rest) "<<")) (car after))]
                    ;; What is before it with no space between is the number of
                    ;; the file that it is about.
                    [command
                     (if (and (pair? command) (word? (car command)) (= (end-of (car command)) (start-of (car rest)))
                              (for-all char-numeric? (string->list (raw (car command)))))
                         (cdr command)
                         command)])
               (loop (if target (cdr after) after)
                 (cons (if target (list 'redirect "" (start-of (car rest)) (end-of target)) (car rest)) command)
                 (or writes? (and target (write? (cadar rest) (plain target))))
                 parts))]
            [else (loop (cdr rest) (cons (car rest) command) writes? parts)]))))))
