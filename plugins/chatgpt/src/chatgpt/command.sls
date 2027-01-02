#!chai
(plugin (chatgpt command))
(import (chai) (chatgpt accounts) (chatgpt sign-in) (sessions places) (timers))

;;; chai login chatgpt [NAME] and chai logout chatgpt [NAME], in a terminal.

(define %poll (begin (load-shared-object #f) (foreign-procedure "poll" (u8* unsigned-long int) int)))

;; Whether a read of the standard input would give something, or its end, at once.
(define (%input-waits?)
  (let ([entry (make-bytevector 8 0)])
    (bytevector-s32-native-set! entry 0 0)
    (bytevector-s16-native-set! entry 4 1)
    (> (%poll entry 1 0) 0)))

;; A line that was pasted, or #f, after a moment in which signals are heard. The port is not Chez's console port, whose
;; read keeps other threads from collecting.
(define %pasted
  (let ([typed #f] [ended? #f])
    (lambda ()
      (timers:sleep 1/10)
      (and (not ended?)
           (%input-waits?)
           (begin
             ;; Without a buffer, so that what has been read is what poll no longer tells of.
             (unless typed (set! typed (open-fd-input-port 0 (buffer-mode none) (make-transcoder (utf-8-codec)))))
             (let ([line (get-line typed)])
               (cond
                 [(eof-object? line) (set! ended? #t) #f]
                 [else (%trimmed line)])))))))

(define (%trimmed line)
  (let* ([n (string-length line)]
         [from (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref line i))) (loop (+ i 1)) i))]
         [to (let loop ([i n]) (if (and (> i from) (char-whitespace? (string-ref line (- i 1)))) (loop (- i 1)) i))])
    (and (< from to) (substring line from to))))

(define (%say text . arguments)
  (apply fprintf (current-output-port) text arguments)
  (flush-output-port (current-output-port)))

;; Other users can read a program's arguments, and the address holds what a sign-in is answered with: what opens the
;; browser is given a file that only this user can read, which sends the browser on.
(define %sent-on (format "~a/chatgpt/sign-in.~a.html" (data-folder) (get-process-id)))

(define (%remove-sent-on!) (when (file-exists? %sent-on) (delete-file %sent-on)))

;; The address is percent-encoded, so & is all that HTML needs changed in it.
(define (%write-sent-on! url)
  (let ([url (apply string-append (map (lambda (c) (if (char=? c #\&) "&amp;" (string c))) (string->list url)))])
    (write-private! %sent-on
      (format "<!doctype html><meta charset=\"utf-8\"><meta http-equiv=\"refresh\" content=\"0;url=~a\">\
               <title>Chai</title><a href=\"~a\">Sign in to ChatGPT</a>\n" url url))))

(define (%quoted text)
  (format "'~a'"
    (apply string-append (map (lambda (c) (if (char=? c #\') "'\\''" (string c))) (string->list text)))))

(define (%show url redirect hinted)
  (%say "Sign in to ChatGPT in the browser, at this address:\n\n~a\n\n" url)
  (%say "When the browser is on another computer, it ends at a page that does not load, whose address starts with\n")
  (%say "~a. Copy that whole address, paste it here and press return.\n" redirect)
  (let ([opener (if (memq (machine-type) '(a6osx ta6osx arm64osx tarm64osx))
                    "open"
                    (and (or (getenv "DISPLAY") (getenv "WAYLAND_DISPLAY")) "xdg-open"))])
    (when opener
      (%write-sent-on! hinted)
      (system (format "~a ~a >/dev/null 2>&1 &" opener (%quoted %sent-on))))))

(define (run verb . arguments)
  (let ([name (if (pair? arguments) (car arguments) "default")])
    (unless (and (member verb '("login" "logout")) (<= (length arguments) 1))
      (errorf #f "it is: chai login chatgpt [NAME], or chai logout chatgpt [NAME]"))
    (unless (account-name? name)
      (errorf #f "~a cannot name an account: use small letters, digits, - and _" name))
    (if (string=? verb "login")
        (let-values ([(email models)
                      (begin
                        (on-exit %remove-sent-on!)
                        (sign-in! name %show %pasted (lambda (why) (%say "~a\n" why)) (lambda (save) (save))))])
          (%remove-sent-on!)
          (%say "Signed in~a, as the account ~a.\n" (if email (string-append " as " email) "") name)
          (unless (null? models)
            (let ([suffix (if (string=? name "default") "" (string-append "@" name))])
              (%say "Its models:~{ chatgpt/~a~}\n" (map (lambda (m) (string-append m suffix)) models)))))
        (case (sign-out! name)
          [(absent) (%say "The account ~a is not signed in.\n" name)]
          [(#t) (%say "Signed out of the account ~a.\n" name)]
          [else
           (%say "The account ~a is forgotten here, but OpenAI did not confirm that its sign-in has ended.\n" name)
           (%say "You can disconnect Chai in ChatGPT's settings.\n")]))))
