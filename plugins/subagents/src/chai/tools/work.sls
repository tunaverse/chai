;;; The model's hold on work that it left going on.
(library (chai tools work)
  (export work-tool)
  (import (chezscheme) (chai plugin))

  ;; What only the user is shown is not the model's to know of.
  (define (of-user? w) (equal? (json-ref w "end") "shown"))

  (define (listed session)
    (let ([works (remp of-user? (session-works session))])
      (if (null? works)
          "Nothing goes on."
          (apply string-append "These go on:"
            (map (lambda (w) (format "\n~a (~a)" (json-ref w "work") (json-ref w "tool"))) works)))))

  (define (read-it session name from)
    (let-values ([(text at running?) (work-output session name from)])
      (define end (+ at (string-length text)))
      (done
        (format "~a\n[~a. ~a]" text (if running? "It goes on" "It has ended")
          (if (> at from) (format "What is before character ~a is not kept. This ends at ~a" at end) (format "This ends at character ~a" end))))))

  (define (wait call name seconds)
    (let-values ([(why work) (wait-for-work call name (and seconds (* 1000 seconds)))])
      (done
        (case why
          [(ended) (format "~a has ended. What came of it follows." work)]
          [(asks) (format "~a asks you something, which follows. Answer it with message." work)]
          [(message) "The user has something to say, so the wait is over. The work goes on."]
          [(time) "The time is up. The work goes on."]
          [else (if name (format "~a does not go on." name) "Nothing goes on.")]))))

  (define (start call)
    (define session (call-session call))
    (define name (call-argument call "work"))
    (define action (call-argument call "action"))
    (define text (call-argument call "text"))
    (define seconds (call-argument call "seconds"))
    (define from (or (call-argument call "from") 0))
    (cond
      [(not (or (not name) (string? name))) (failed "work must be a name")]
      [(exists (lambda (w) (and (of-user? w) (equal? (json-ref w "work") name))) (session-works session))
       (failed (format "~a is not yours." name))]
      [(equal? action "list") (done (listed session))]
      [(equal? action "wait")
       (if (or (not seconds) (and (real? seconds) (> seconds 0)))
           (wait call name seconds)
           (failed "seconds must be a number above 0"))]
      [(not (member action '("read" "message" "stop"))) (failed "action must be list, read, wait, message or stop")]
      [(not name) (failed "work must say which")]
      [(equal? action "read")
       (if (and (fixnum? from) (>= from 0)) (read-it session name from) (failed "from must be a number of characters"))]
      [(equal? action "stop")
       (stop-work! session name)
       (done (format "~a was told to end." name))]
      [(string? text)
       (message-work! session name text (call-id call))
       (done "It has your message.")]
      [else (failed "text must be a string")]))

  (define work-tool
    (make-agent-tool "work"
      "Work of yours that goes on in the background. You are told when it ends, so wait only when you have nothing else to do. list; read what it has written so far; wait until it ends, or the first of all does when you name none; message an agent, or answer what it asked you; stop it."
      '(("type" . "object")
        ("properties"
          ("action" ("type" . "string") ("enum" . #("list" "read" "wait" "message" "stop")))
          ("work" ("type" . "string") ("description" . "Its name, such as bash-1"))
          ("text" ("type" . "string") ("description" . "For message"))
          ("from" ("type" . "number") ("description" . "For read: the character to begin at, 0 when left out"))
          ("seconds" ("type" . "number") ("description" . "For wait: how long at most")))
        ("required" . #("action")))
      start #f #f '(reads-only (touches (action . work) (names "action"))))))
