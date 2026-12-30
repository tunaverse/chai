#!chai
(import (chai) (test) (skills prompts))

(define root (format "~a/prompts-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id)))

(define (write! folder name text)
  (let loop ([path (string-append root "/" folder)])
    (unless (file-directory? path)
      (loop (path-parent path))
      (mkdir path)))
  (call-with-output-file (string-append root "/" folder "/" name)
    (lambda (out) (put-string out text))
    'replace))

(define (found . places)
  (define complaints '())
  (define prompts
    (prompts-in (map (lambda (place) (string-append root "/" place)) places)
      (lambda (text) (set! complaints (cons text complaints)))))
  (values prompts complaints))

(define (listed prompts)
  (map (lambda (p) (list (prompt-name p) (prompt-description p) (prompt-hint p))) prompts))

(test "a prompt is a .md file directly in a folder, described by its head or by its first line"
  (write! "a" "head.md" "---\ndescription: From the head\nargument-hint: \"[focus]\"\n---\nBody.\n")
  (write! "a" "list.md" "---\nargument-hint: [focus]\n---\n\nThe first line, which is long enough that its end is left out of the list.\n")
  (write! "a" "bare.md" "\n  \nJust text.\n")
  (write! "a" "notes.txt" "no prompt")
  (write! "a/below" "deeper.md" "no prompt either")
  (let-values ([(prompts complaints) (found "a" "none")])
    (check-equal?
      '(("bare" "Just text." #f)
        ("head" "From the head" "[focus]")
        ("list" "The first line, which is long enough that its end is left ou..." #f))
      (listed prompts))
    (check-equal? '() complaints)))

(test "of two prompts with one name the nearer is taken, and the other is named"
  (write! "near" "same.md" "Near.")
  (write! "far" "same.md" "Far.")
  (let-values ([(prompts complaints) (found "near" "far")])
    (check-equal? "Near." (expand-prompt prompts "/same"))
    (check-equal? 1 (length complaints))))

(define (filled text typed)
  (write! "f" "p.md" text)
  (let-values ([(prompts complaints) (found "f")]) (expand-prompt prompts typed)))

(test "words are put where the prompt asks for them"
  (check-equal? "1=a 2=b c 3=d 4= all=a b c d" (filled "1=$1 2=$2 3=$3 4=$4 all=$@" "/p a \"b c\"   d"))
  (check-equal? "a b|a b" (filled "$ARGUMENTS|${ARGUMENTS:-none}" "/p a\nb"))
  (check-equal? "d e nothing." (filled "${1:-d} ${2:-e} ${@:-nothing.}" "/p"))
  (check-equal? "x-|b c|b||x b c" (filled "${1:-d}${4:--}|${@:2}|${@:2:1}|${@:9}|${@:0}" "/p x b c"))
  (check-equal? "[] 2" (filled "[$1] $2" "/p '' 2"))
  (check-equal? "a $ ${x} ${@:} $x" (filled "a $ ${x} ${@:} $$0x" "/p")))

(test "a quote groups only at the start of a word, and nothing put in is filled in again"
  (check-equal? "[doesn't] [say \"hi\"] ['open] [one]" (filled "[$1] [$2] [$3] [$4]" "/p doesn't \"say \\\"hi\\\"\" 'open one"))
  (check-equal? "$2 ${@:-x}" (filled "$1" "/p '$2 ${@:-x}'")))

(test "what calls no prompt is left as it is"
  (check-equal? #f (filled "Body." "/other words"))
  (check-equal? #f (filled "Body." "p words"))
  (check-equal? #f (filled "Body." "/pp"))
  (check-equal? "Body." (filled "---\ndescription: D\n---\n\nBody.\n\n" "/p ignored")))
