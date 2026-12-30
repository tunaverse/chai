(library (web page)
  (export file-text passages reading-seconds)
  (import (chezscheme) (html read) (html tree) (url))

  ;; A page is someone else's, and reading one must not cost whatever its writer likes.
  (define %most-deep 256)
  (define reading-seconds (make-parameter 10))

  (define (blank? c) (char-whitespace? c))

  (define (starts? text start)
    (let ([n (string-length start)]) (and (>= (string-length text) n) (string=? (substring text 0 n) start))))

  (define (index-of text part from)
    (let ([n (string-length part)])
      (let look ([i from])
        (and (<= (+ i n) (string-length text))
             (if (string=? (substring text i (+ i n)) part) i (look (+ i 1)))))))

  ;; The same length as TEXT, which string-downcase does not promise.
  (define (lower text)
    (let ([made (string-copy text)])
      (do ([i 0 (+ i 1)]) ((= i (string-length made)) made)
        (string-set! made i (char-downcase (string-ref made i))))))

  ;;; The type and the characters of what was sent

  (define (media-type type)
    (if type
        (let* ([type (lower type)] [end (or (index-of type ";" 0) (string-length type))])
          (list->string (remp blank? (string->list (substring type 0 end)))))
        ""))

  (define (charset-in text)
    (let ([at (index-of (lower text) "charset=" 0)])
      (and at
           (let* ([from (+ at 8)]
                  [quoted? (and (< from (string-length text)) (memv (string-ref text from) '(#\" #\')))]
                  [from (if quoted? (+ from 1) from)])
             (let loop ([i from])
               (if (and (< i (string-length text))
                        (let ([c (string-ref text i)])
                          (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_ #\.)))))
                   (loop (+ i 1))
                   (lower (substring text from i))))))))

  (define (decoded bytes charset)
    (define (with codec)
      (bytevector->string bytes (make-transcoder codec (eol-style none) (error-handling-mode replace))))
    (cond
      [(or (not charset) (member charset '("utf-8" "utf8" "us-ascii"))) (with (utf-8-codec))]
      [(member charset '("iso-8859-1" "latin1" "windows-1252")) (with (latin-1-codec))]
      [else (guard (c [#t (with (utf-8-codec))]) (with (iconv-codec (string-upcase charset))))]))

  (define (text-bytes? bytes)
    (let loop ([i 0])
      (or (= i (min 4096 (bytevector-length bytes)))
          (and (not (= (bytevector-u8-ref bytes i) 0)) (loop (+ i 1))))))

  ;;; HTML as text, with the marks of Markdown

  (define (attribute element name)
    (let ([found (find (lambda (a) (string=? (html-attribute-name a) name)) (html-element-attributes element))])
      (and found (html-attribute-value found))))

  (define (named element) (and (html-element? element) (html-element-name element)))

  ;; What is not the page's text, and what a reader of the page does not see, which could say anything to a model.
  (define (unread? element)
    (or (member (html-element-name element)
          '("script" "style" "template" "svg" "math" "canvas" "iframe" "object" "select" "button" "input" "textarea"
             "nav" "aside" "head"))
        (attribute element "hidden")
        (equal? (attribute element "aria-hidden") "true")
        (let ([style (attribute element "style")])
          (and style
               (let ([style (list->string (remp blank? (string->list (lower style))))])
                 (or (index-of style "display:none" 0) (index-of style "visibility:hidden" 0)))))))

  (define blocks
    '("p" "div" "section" "article" "main" "header" "footer" "ul" "ol" "table" "blockquote" "figure" "dl" "form"
       "h1" "h2" "h3" "h4" "h5" "h6"))

  (define (children node)
    (cond
      [(html-element? node) (html-element-children node)]
      [(html-document? node) (html-document-children node)]
      [else '()]))

  (define (first-element node name)
    (let search ([node node])
      (if (equal? (named node) name) node (exists search (children node)))))

    (define (one-line text)
    (let-values ([(out made) (open-string-output-port)])
      (let loop ([i 0] [space? #f] [any? #f])
        (if (= i (string-length text))
            (made)
            (let ([c (string-ref text i)])
              (cond
                [(blank? c) (loop (+ i 1) #t any?)]
                [else
                 (when (and space? any?) (put-char out #\space))
                 (put-char out c)
                 (loop (+ i 1) #f #t)]))))))

  (define (link href base)
    (and href (> (string-length href) 0) (not (char=? (string-ref href 0) #\#))
         (let ([u (string->url href base)])
           (and u (member (url-scheme u) '("http" "https")) (url->string u)))))

  (define (rendered root base deadline)
    (define-values (out made) (open-string-output-port))
    (define (within! depth)
      (when (> depth %most-deep) (errorf #f "the page is too deeply nested to be read"))
      (when (>= (real-time) deadline) (errorf #f "the page takes too long to be read")))
    ;; All the text below NODE as it stands, into one port: a string made of each level's would be copied at each.
    (define (raw node depth)
      (call-with-string-output-port
        (lambda (port)
          (let put ([node node] [depth depth])
            (within! depth)
            (cond
              [(html-text? node) (put-string port (html-text-data node))]
              [(not (and (html-element? node) (unread? node)))
               (for-each (lambda (child) (put child (+ depth 1))) (children node))])))))
    ;; What is owed before the next character: line ends, or a space.
    (define lines 0)
    (define space? #f)
    (define written? #f)
    ;; The first of a list's item stays on the line of its mark, though it is a block of its own.
    (define marked? #f)
    (define (owe! n) (set! lines (max lines n)))
    (define (put! text)
      (when written?
        (cond
          [marked? (put-char out #\space)]
          [(> lines 0) (do ([i 0 (+ i 1)]) ((= i lines)) (put-char out #\newline))]
          [space? (put-char out #\space)]))
      (set! lines 0)
      (set! space? #f)
      (set! marked? #f)
      (set! written? #t)
      (put-string out text))
    (define (words! text)
      (let loop ([i 0] [from #f])
        (define (flush!) (when from (put! (substring text from i))))
        (cond
          [(= i (string-length text)) (flush!)]
          [(blank? (string-ref text i)) (flush!) (set! space? #t) (loop (+ i 1) #f)]
          [else (loop (+ i 1) (or from i))])))
    (define (walk-all node depth) (for-each (lambda (child) (walk child (+ depth 1))) (children node)))
    (define (walk node depth)
      (within! depth)
      (cond
        [(html-text? node) (words! (html-text-data node))]
        [(not (html-element? node)) (walk-all node depth)]
        [(unread? node) (void)]
        [else
         (let ([name (html-element-name node)])
           (cond
             [(member name '("h1" "h2" "h3" "h4" "h5" "h6"))
              (let ([text (one-line (raw node depth))])
                (unless (string=? text "")
                  (owe! 2)
                  (put! (string-append
                          (make-string (- (char->integer (string-ref name 1)) (char->integer #\0)) #\#) " " text))
                  (owe! 2)))]
             [(string=? name "a")
              (let ([url (link (attribute node "href") base)])
                (if url
                    (let ([text (one-line (raw node depth))])
                      (unless (string=? text "")
                        (set! space? #t)
                        (put! (format "[~a](~a)" text url))))
                    (walk-all node depth)))]
             [(string=? name "br") (owe! 1)]
             [(string=? name "hr") (owe! 2)]
             [(string=? name "li")
              (owe! 1) (put! "-") (set! marked? #t) (walk-all node depth) (set! marked? #f) (owe! 1)]
             [(member name '("tr" "dt" "dd" "caption" "figcaption")) (owe! 1) (walk-all node depth) (owe! 1)]
             [(member name '("td" "th")) (walk-all node depth) (set! space? #t) (put! "|") (set! space? #t)]
             [(string=? name "pre")
              (owe! 2)
              (put! (string-append "```\n" (raw node depth) "\n```"))
              (owe! 2)]
             [(member name blocks) (owe! 2) (walk-all node depth) (owe! 2)]
             [else (walk-all node depth)]))]))
    (walk root 0)
    (made))

  (define (html-as-text text url)
    (guard (c [(or (html-nesting-limit-condition? c) (html-element-limit-condition? c))
               (errorf #f "the page is too deeply nested or has too many elements to be read")])
      (let* ([deadline (+ (real-time) (* 1000 (reading-seconds)))]
             [document (read-html text)] [base (string->url url)]
             [title (let ([found (first-element document "title")]) (if found (one-line (raw-title found)) ""))]
             [main (first-element document "main")]
             [body (rendered (or main (first-element document "body") document) base deadline)])
        (if (string=? title "") body (string-append "# " title "\n\n" body)))))

  ;; title is in head, which raw passes over.
  (define (raw-title element)
    (apply string-append (map (lambda (n) (if (html-text? n) (html-text-data n) "")) (children element))))

  (define (file-text bytes type url)
    "The text of BYTES, sent from the address URL as TYPE, a content type or #f: HTML as readable text, and what is text
as it is. #f for what is none."
    (let ([media (media-type type)])
      (define (characters)
        (decoded bytes (or (and type (charset-in type))
                           (charset-in (decoded (let ([head (make-bytevector (min 2048 (bytevector-length bytes)))])
                                                  (bytevector-copy! bytes 0 head 0 (bytevector-length head))
                                                  head)
                                         "iso-8859-1")))))
      (cond
        [(member media '("text/html" "application/xhtml+xml")) (html-as-text (characters) url)]
        [(or (starts? media "text/")
             (member media '("application/json" "application/xml" "application/javascript" "application/yaml"
                              "application/toml" "application/x-sh"))
             (and (member media '("" "application/octet-stream")) (text-bytes? bytes)))
         (decoded bytes (and type (charset-in type)))]
        [(and (> (string-length media) 4)
              (member (substring media (- (string-length media) 4) (string-length media)) '("+xml" "json")))
         (characters)]
        [else #f])))

  ;;; Finding words

  (define %around 300)
  (define %most-passages 8)

  (define (occurrences text part)
    (let loop ([from 0] [found '()])
      (let ([at (index-of text part from)])
        (if at (loop (+ at (string-length part)) (cons at found)) (reverse found)))))

  (define (words-of text)
    (let loop ([i 0] [from #f] [found '()])
      (define (with) (if from (cons (substring text from i) found) found))
      (cond
        [(= i (string-length text)) (reverse (with))]
        [(blank? (string-ref text i)) (loop (+ i 1) #f (with))]
        [else (loop (+ i 1) (or from i) found)])))

  (define (passages text find)
    "Where TEXT has the words FIND, without regard to case: pairs of where a passage begins and ends, in their order.
The phrase as a whole counts; where TEXT has it nowhere, each word does, and the passages with most of them are taken."
    (let* ([text (lower text)] [find (lower find)] [words (words-of find)]
           [whole (if (null? words) '() (occurrences text find))]
           [sought (if (null? whole) words (list find))]
           [at (if (null? whole)
                   (list-sort < (apply append (map (lambda (word) (occurrences text word)) words)))
                   whole)])
      ;; Those that touch are one passage.
      (define spans
        (let loop ([at at] [found '()])
          (if (null? at)
              (reverse found)
              (let ([from (max 0 (- (car at) %around))] [to (min (string-length text) (+ (car at) %around))])
                (if (and (pair? found) (<= from (cdar found)) (<= (- to (caar found)) (* 4 %around)))
                    (loop (cdr at) (cons (cons (caar found) to) (cdr found)))
                    (loop (cdr at) (cons (cons from to) found)))))))
      (define (score span)
        (let ([part (substring text (car span) (cdr span))])
          (length (filter (lambda (word) (index-of part word 0)) sought))))
      (let ([best (list-sort (lambda (a b) (> (score a) (score b))) spans)])
        (list-sort (lambda (a b) (< (car a) (car b)))
          (list-head best (min %most-passages (length best))))))))
