;;; The program's read, write and edit, called as the loop calls them.
(import (except (chezscheme) read write) (test) (support) (scripted) (chai engine) (host) (only (chai engine system) path-join)
  (chai tools files))

(define (add tool) (lambda () (register-tool! tool)))

;; Each STEP is a list of calls; gives the results, each (NAME OUTCOME TEXT).
(define (results-of folder . calls)
  (let ([script (make-script (list (cons "go" (append (map list calls) '("end")))))])
    (call-with-engine folder
      (scripted-plugins script (add read-tool) (add write-tool) (add edit-tool))
      (lambda (engine)
        (let ([s (create-session! engine (work-folder-of folder))])
          (say engine s "go")
          (results engine s))))))

(define-syntax with-folder
  (syntax-rules ()
    [(_ (folder path) body ...)
     (let* ([folder (new-folder)] [path (path-join (work-folder-of folder) "f")])
       (dynamic-wind void (lambda () body ...) (lambda () (remove-folder folder))))]))

(define (put! path bytes)
  (call-with-port (open-file-output-port path (file-options no-fail))
    (lambda (out) (put-bytevector out (if (string? bytes) (string->utf8 bytes) bytes)))))
(define (bytes-in path)
  (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
    (if (eof-object? bytes) (bytevector) bytes)))
(define (text-in path) (utf8->string (bytes-in path)))
(define (edit old new) `(call "edit" ("path" . "f") ("old" . ,old) ("new" . ,new)))
(define (write content) `(call "write" ("path" . "f") ("content" . ,content)))
(define (outcome result) (cadr result))
(define (text result) (caddr result))

(define mark '(#xEF #xBB #xBF))
(define (marked text) (u8-list->bytevector (append mark (bytevector->u8-list (string->utf8 text)))))

;; BEFORE, a call, and what the file holds then.
(define-syntax check-change
  (syntax-rules ()
    [(_ before call after)
     (with-folder (folder path)
       (put! path before)
       (let ([result (car (results-of folder call))])
         (check-equal? "done" (outcome result))
         (check-equal? (if (string? after) (string->utf8 after) after) (bytes-in path))
         (check-equal? '("f") (directory-list (work-folder-of folder)))))]))

(define-syntax check-refused
  (syntax-rules ()
    [(_ before call said)
     (with-folder (folder path)
       (put! path before)
       (let ([result (car (results-of folder call))])
         (check-equal? "failed" (outcome result))
         (check (contains? (text result) said))
         (check-equal? (if (string? before) (string->utf8 before) before) (bytes-in path))
         (check-equal? '("f") (directory-list (work-folder-of folder)))))]))

(test "an edit changes what it names and nothing else"
  (check-change "one\ntwo\n" (edit "two" "2") "one\n2\n")
  (check-change "one" (edit "one" "") "")
  (check-change "é𝄞\n" (edit "𝄞" "e") "ée\n"))

(test "an edit keeps the byte-order mark and the line endings, whatever kind the text given has"
  (check-change (marked "one\n") (edit "one" "1") (marked "1\n"))
  (check-change "a\r\nb\r\nc\r\n" (edit "a\nb" "x\ny\nz") "x\r\ny\r\nz\r\nc\r\n")
  (check-change "a\r\nb\r\n" (edit "a\r\nb" "x\r\ny") "x\r\ny\r\n")
  (check-change "a\r\nb\r\n" (edit "b" "x\ny") "a\r\nx\r\ny\r\n")
  (check-change (marked "a\r\nb\r\n") (edit "a\n" "") (marked "b\r\n"))
  ;; Of lines of both kinds, those that are not named stay as they are.
  (check-change "a\r\nb\nc\r\nd\n" (edit "b\nc" "x\ny") "a\r\nx\ny\r\nd\n")
  (check-change "a\r\nb\nc\n" (edit "b\nc\n" "x\ny\n") "a\r\nx\ny\n")
  (check-change "a\rb\n" (edit "b" "c") "a\rc\n"))

(test "an edit of what is not there, there twice, or no text at all changes nothing"
  (check-refused "one\n" (edit "two" "2") "not in the file")
  (check-refused "one\none\none\n" (edit "one" "1") "3 times")
  (check-refused "aaa" (edit "aa" "b") "2 times")
  (check-refused "one" (edit "" "b") "empty")
  (check-refused #vu8(#x63 #x61 #x66 #xE9 #x0A) (edit "caf" "tea") "not UTF-8")
  (check-refused #vu8(#x63 #x61 #x66 #xE9 #x0A) (write "tea") "not UTF-8"))

(test "a write replaces the text, and keeps the mark and the line endings that were there"
  (check-change "one\n" (write "two\n") "two\n")
  (check-change (marked "one\r\n") (write "two\nthree\n") (marked "two\r\nthree\r\n"))
  (check-change "a\r\nb\n" (write "x\ny\n") "x\ny\n")
  (check-change "a\r\n" (write "x\r\ny\n") "x\r\ny\r\n"))

(test "a write makes a file, and the folders it is in"
  (with-folder (folder path)
    (let ([results (results-of folder '(call "write" ("path" . "a/b/new") ("content" . "é"))
                     '(call "write" ("path" . "a/b/new") ("content" . "é"))
                     '(call "write" ("path" . "a/b") ("content" . "x")))])
      (check-equal? '("done" "done" "failed") (map outcome results))
      (check (contains? (text (cadr results)) "already"))
      (check (contains? (text (caddr results)) "a folder"))
      (check-equal? "é" (text-in (path-join (work-folder-of folder) "a/b/new"))))))

(test "a change goes to the file behind a link, and keeps its mode, its other names and the link"
  (with-folder (folder path)
    (let* ([work (work-folder-of folder)] [real (path-join work "real")] [other (path-join work "other")])
      (put! real "one\n")
      (chmod real #o751)
      (system (format "ln -s real '~a'" path))
      (check-equal? '("done") (map outcome (results-of folder (edit "one" "two"))))
      (check (file-symbolic-link? path))
      (check-equal? #o751 (get-mode real))
      (check-equal? "two\n" (text-in real))
      (system (format "ln '~a' '~a'" real other))
      (check-equal? '("done" "done") (map outcome (results-of folder (edit "two" "a longer one") (edit "a longer one" "3"))))
      (check-equal? "3\n" (text-in other))
      (check-equal? "3\n" (text-in real))
      (delete-file real)
      (check-equal? '("failed") (map outcome (results-of folder (write "x")))))))

(define (lines from to)
  (apply string-append (map (lambda (i) (format "line ~a\n" i)) (list-tail (iota (+ to 1)) from))))

(define (read . more) `(call "read" ("path" . "f") ,@more))

(test "a file is read by lines, and says how to go on"
  (with-folder (folder path)
    (put! path (lines 1 5000))
    (let ([texts
           (map text
             (results-of folder (read) (read '("from" . 2001) '("lines" . 2)) (read '("from" . 4999))
               (read '("from" . 5001)) (read '("lines" . 0))))])
      (check-equal? (string-append (lines 1 2000) "[There is more. Read on with from = 2001.]") (car texts))
      (check-equal? "line 2001\nline 2002\n[There is more. Read on with from = 2003.]" (cadr texts))
      (check-equal? "line 4999\nline 5000\n" (caddr texts))
      (check (contains? (cadddr texts) "only 5000 lines"))
      (check (contains? (list-ref texts 4) "above 0")))))

(test "a long line is cut, and what is no text says so"
  (with-folder (folder path)
    (put! path (string-append (make-string 50000 #\a) "\nb\n"))
    (let ([texts (map text (results-of folder (read) (read '("from" . 2))))])
      (check (contains? (car texts) "\n[Line 1 goes on."))
      (check (contains? (car texts) "from = 2.]"))
      (check-equal? "b\n" (cadr texts)))
    (put! path #vu8(#x63 #x61 #x66 #xE9 #x0A))
    (check (contains? (text (car (results-of folder (read)))) "not UTF-8"))
    (put! path (marked "one\n"))
    (check-equal? "one\n" (text (car (results-of folder (read)))))
    (put! path "")
    (check-equal? "" (text (car (results-of folder (read)))))
    (check (contains? (text (car (results-of folder '(call "read" ("path" . "."))))) "folder"))
    (check (contains? (text (car (results-of folder '(call "read" ("path" . "none"))))) "no such file"))))

(test "edits of one file under different names follow one another"
  (with-folder (folder path)
    (put! path (lines 0 19))
    (system (format "ln -s f '~a'" (path-join (work-folder-of folder) "g")))
    (let ([script
           (make-script
             (list
               (list "go"
                 (map (lambda (i)
                        `(call "edit" ("path" . ,(if (even? i) "f" "../work/g")) ("old" . ,(format "line ~a\n" i))
                           ("new" . ,(format "done ~a\n" i))))
                      (iota 20))
                 "end")))])
      (call-with-engine folder (scripted-plugins script (add edit-tool))
        (lambda (engine)
          (let ([s (create-session! engine (work-folder-of folder))])
            (say engine s "go")
            (check-equal? (make-list 20 "done") (outcomes engine s))))))
    (check-equal? (apply string-append (map (lambda (i) (format "done ~a\n" i)) (iota 20))) (text-in path))))

(define (call-with-home home thunk)
  (let ([old (getenv "HOME")])
    (dynamic-wind (lambda () (putenv "HOME" home)) thunk (lambda () (putenv "HOME" old)))))

(test "a path that begins with ~ is in the user's home, and any other name with one is a file's own"
  (with-folder (folder path)
    (let ([notes (path-join folder "notes")])
      (put! notes "one\n")
      (call-with-home folder
        (lambda ()
          (check-equal? '("one\n" "done" "done" "failed")
            (let ([all
                   (results-of folder '(call "read" ("path" . "~/notes"))
                     '(call "edit" ("path" . "~/notes") ("old" . "one") ("new" . "two"))
                     '(call "write" ("path" . "~/new/f") ("content" . "x"))
                     '(call "write" ("path" . "~") ("content" . "x")))])
              (cons (text (car all)) (map outcome (cdr all)))))))
      (check-equal? "two\n" (text-in notes))
      (check-equal? "x" (text-in (path-join folder "new/f")))
      (check-equal? '("done") (map outcome (results-of folder '(call "write" ("path" . "~f") ("content" . "y")))))
      (check-equal? "y" (text-in (path-join (work-folder-of folder) "~f"))))))

(define (put-zeros! path size)
  (call-with-port (open-file-output-port path (file-options no-fail))
    (lambda (out)
      (set-port-position! out (- size 1))
      (put-u8 out 0))))

(test "of a file larger than the memory only what is asked for is read, and it is not changed"
  (with-folder (folder path)
    (put-zeros! path 20000000000)
    (let ([all (results-of folder (read '("lines" . 1)) (edit "a" "b") (write "x"))])
      (check-equal? '("done" "failed" "failed") (map outcome all))
      (check (contains? (text (car all)) "[Line 1 goes on."))
      (for-each (lambda (r) (check (contains? (text r) "larger than 8 MB"))) (cdr all)))))

(test "a change that would make a file too large for the next one is refused"
  (with-folder (folder path)
    (put! path (string-append (make-string 8388600 #\a) "b"))
    (let ([all (results-of folder (edit "b" "123456789"))])
      (check-equal? '("failed") (map outcome all))
      (check (contains? (text (car all)) "8 MB")))
    (check-equal? 8388601 (bytevector-length (bytes-in path)))
    (check-equal? '("done") (map outcome (results-of folder (edit "b" "12345678"))))))

(test "a part deep in a long file is found, whatever its lines end with"
  (with-folder (folder path)
    (let* ([line (string->utf8 "0123456é\r\n")] [n (bytevector-length line)] [count 400000] [all (make-bytevector (+ 3 (* n count)))])
      (bytevector-copy! (u8-list->bytevector mark) 0 all 0 3)
      (do ([i 0 (+ i 1)]) ((= i count)) (bytevector-copy! line 0 all (+ 3 (* n i)) n))
      (put! path all)
      (let ([texts
             (map text
               (results-of folder (read '("from" . 399999)) (read '("lines" . 1)) (read '("from" . 200000) '("lines" . 1))
                 (read '("from" . 400001))))])
        (check-equal? "0123456é\r\n0123456é\r\n" (car texts))
        (check-equal? "0123456é\r\n[There is more. Read on with from = 2.]" (cadr texts))
        (check-equal? "0123456é\r\n[There is more. Read on with from = 200001.]" (caddr texts))
        (check (contains? (cadddr texts) "only 400000 lines"))))
    (put! path "a\nb")
    (let ([texts (map text (results-of folder (read '("from" . 2)) (read '("from" . 3))))])
      (check-equal? "b" (car texts))
      (check (contains? (cadr texts) "only 2 lines")))
    ;; Characters of four bytes, more of them than are shown at once.
    (put! path (make-string 36001 #\x1D11E))
    (check (contains? (text (car (results-of folder (read)))) "\x1D11E;\n[Line 1 goes on."))
    (put! path (make-string 36000 #\x1D11E))
    (check-equal? (make-string 36000 #\x1D11E) (text (car (results-of folder (read)))))))

(test "a file that its user made read-only is left as it is"
  (with-folder (folder path)
    (put! path "one\n")
    (chmod path #o444)
    (let ([all (results-of folder (edit "one" "two") (write "two\n"))])
      (check-equal? '("failed" "failed") (map outcome all))
      (for-each (lambda (r) (check (contains? (text r) "may not be written"))) all))
    (check-equal? "one\n" (text-in path))
    (check-equal? '("f") (directory-list (work-folder-of folder)))))
