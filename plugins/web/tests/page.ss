#!chai
(import (chai) (test) (web page) (web address) (web kept))

(define (text html) (file-text (string->utf8 html) "text/html; charset=utf-8" "http://example.org/a/b"))

(test "a page is read as its title and text, with headings, lists, links and code"
  (check-equal?
    "# The title\n\n## A heading\n\nSome [link](http://example.org/a/c) and `x`.\n\n- one\n- two\n\n-\n\n\
     ```\n  kept  as is\n```"
    (text "<html><head><title> The  title </title><style>p{}</style></head><body><h2>A\n heading</h2>
           <p>Some <a href='c'>link</a> and `x`.</p><ul><li>one</li><li> <p>two</p> </li><li></li></ul>
           <pre>  kept  as is</pre></body></html>")))

(test "what a reader does not see is not read, and main is read alone"
  (check-equal? "Seen."
    (text "<body><nav>Menu</nav><div hidden>secret</div><p style='display: none'>no</p><script>x()</script>
           <span aria-hidden='true'>no</span><p>Seen.</p></body>"))
  (check-equal? "The matter." (text "<body><header>Head</header><main><p>The matter.</p></main><footer>Foot</footer>")))

(test "text keeps its form, another charset is read, and what is no text is none"
  (check-equal? "a\n b" (file-text (string->utf8 "a\n b") "text/plain" "http://example.org/"))
  (check-equal? "\xe9;" (file-text #vu8(#xe9) "text/plain; charset=ISO-8859-1" "http://example.org/"))
  (check-equal? "\xe9;"
    (file-text (bytevector 60 112 62 #xe9 60 47 112 62) "text/html; charset=windows-1252" "http://x/"))
  (check-equal? "{}" (file-text (string->utf8 "{}") "application/problem+json" "http://example.org/"))
  (check-equal? #f (file-text (string->utf8 "%PDF-1.7") "application/pdf" "http://example.org/"))
  (check-equal? #f (file-text #vu8(0 1 2) "application/octet-stream" "http://example.org/")))

(test "words are found as a phrase, and else one by one"
  (define page (string-append (make-string 1000 #\x) " The Green Door " (make-string 1000 #\x) " a door "
                 (make-string 1000 #\x)))
  (define (found words) (map (lambda (span) (substring page (car span) (cdr span))) (passages page words)))
  (check-equal? 1 (length (found "green door")))
  (check-equal? 2 (length (found "door green-nothing")))
  (check-equal? '() (found "window")))

(test "an address of this computer or a private network is local, and a public one is not"
  (define (local? host) (local-address? (cdar (addresses host 80))))
  (for-each (lambda (host) (check (local? host)))
    '("127.0.0.1" "0.0.0.0" "10.1.2.3" "172.20.0.1" "192.168.1.1" "169.254.169.254" "100.100.0.1" "224.0.0.1" "::1" "::"
       "fe80::1" "fc00::1" "ff02::1" "::ffff:127.0.0.1" "64:ff9b::a00:1" "2002:7f00:1::1" "2001:db8::1" "2130706433"
       "localhost"))
  (for-each (lambda (host) (check (not (local? host))))
    '("93.184.215.14" "8.8.8.8" "2606:2800:21f:cb07:6820:80da:af6b:8b2c" "64:ff9b::808:808")))

(define (inside tag levels content)
  (string-append (apply string-append (make-list levels (string-append "<" tag ">"))) content))

(test "a page costs no more for being nested deep, and one that is nested too deep is not read"
  (define long (make-string 1000000 #\x))
  (define page (string-append "<h1>" (inside "div" 200 long)))
  (define before (sstats-bytes (statistics)))
  (check-equal? (string-append "# " long) (text page))
  ;; A string of the text for each level would be 800 MB.
  (check (< (- (sstats-bytes (statistics)) before) 200000000))
  (check-raises error? (text (inside "div" 300 "x"))))

(test "a page that takes too long to be read is given up"
  (parameterize ([reading-seconds 0])
    (check-raises error? (text "<p>x</p>"))))

(test "what the calls of one reply keep at once is all kept"
  (define kept (make-kept (make-mutex)))
  (define (keys thread) (map (lambda (i) (cons thread i)) (iota 20000)))
  (define threads
    (map (lambda (thread)
           (fork-task (lambda (restore) (for-each (lambda (key) (kept-set! kept key key)) (keys thread)))))
      (iota 8)))
  (for-each join-task threads)
  (check (for-all (lambda (thread) (for-all (lambda (key) (kept-ref kept key)) (keys thread))) (iota 8))))
