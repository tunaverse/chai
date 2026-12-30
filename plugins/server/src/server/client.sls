#!chai
(plugin (server client))
(import (chai) (json) (net) (net unix) (timers) (sessions places) (sessions conditions) (server start) (only (ai image) base64))

(define (%field o name) (let ([e (and (list? o) (assoc name o))]) (and e (cdr e))))
(define %mutex (make-mutex))
(define (%print . parts)
  (with-mutex %mutex (for-each (lambda (p) (display p)) parts) (flush-output-port (current-output-port))))

(define %socket #f)
(define %session #f)
;; What is on the screen: the last record, and the request whose reply is coming in.
(define %n 0)
(define %asked #f)
;; What the user's next word is about: the turn, the end of the conversation and the questions that wait,
;; ((number . call) ...), oldest first.
(define %turn #f)
(define %end 1)
(define %questions '())
;; ((number . choices) ...) of the questions that have them.
(define %choices '())
;; The user's messages that no turn has taken, ((number . id) ...), latest first.
(define %unsent '())
;; The call whose output was last asked for, and where each call's next piece begins.
(define %looked #f)
(define %positions '())

;; What changes a session stays here, by the number of its request, until Chai has answered that it is saved, and is sent
;; again under its id to the Chai that follows one that ended before that.
(define %waiting '())
(define %number 0)

(define (%transmit! line)
  (let ([s %socket])
    (and s
         (guard (c [(i/o-error? c) #f])
           (socket-send s (string->utf8 line) 5)
           #t))))

(define (%request! . fields)
  (let-values ([(number line)
                (with-mutex %mutex
                  (set! %number (+ %number 1))
                  (values %number
                    (string-append (json->string (cons `("number" . ,%number) fields)) "\n")))])
    (if (assoc "id" fields)
        (begin
          (with-mutex %mutex (set! %waiting (append %waiting (list (cons number line)))))
          (unless (%transmit! line) (%print "(Chai is not there; it is sent when it is back)\n")))
        (unless (%transmit! line) (%print "(not sent, as Chai is not there)\n")))))

(define (%answered! number)
  (with-mutex %mutex (set! %waiting (remp (lambda (w) (eqv? (car w) number)) %waiting))))
(define (%send-again!) (for-each (lambda (w) (%transmit! (cdr w))) %waiting))

(define (%watch!) (%request! '("do" . "watch") `("session" . ,%session) `("after" . ,%n)))
(define (%show-session! id)
  (set! %session id) (set! %n 0) (set! %asked #f) (set! %turn #f) (set! %end 1) (set! %questions '())
  (set! %choices '()) (set! %unsent '()) (set! %positions '())
  (%watch!))

(define (%first-line text)
  (let ([n (string-length text)])
    (let loop ([i 0])
      (if (or (= i n) (= i 200) (char=? (string-ref text i) #\newline)) (substring text 0 i) (loop (+ i 1))))))

(define (%text-of parts)
  (apply string-append
    (map (lambda (p) (if (equal? (%field p "type") "text") (%field p "text") "")) (vector->list parts))))

(define (%show-record! n type key body)
  (define (field name) (%field body name))
  (define shown? (and %asked (eqv? %asked (field "asked"))))
  (when (and %asked (not shown?) (member type '("asked" "turn-ended"))) (%print " (cut off)\n") (set! %asked #f))
  (when (member type '("asked" "reply" "failed" "started" "ended" "turn-ended" "summary" "note" "moved" "forked"))
    (set! %end n))
  (case type
    [("asked")
     (set! %turn (field "turn"))
     (let ([takes (vector->list (field "takes"))])
       (set! %unsent (remp (lambda (m) (memv (car m) takes)) %unsent)))]
    [("message")
     (%print (if (string=? (field "from") "user") "> " (format "> [~a] " (field "from"))) (field "text")
       (let ([images (field "images")]) (if images (format " (~a pictures)" (vector-length images)) ""))
       (if (field "after") " (for after this turn)" "") "\n")
     (when (and key (string=? (field "from") "user") (> (string-length key) 7))
       (set! %unsent (cons (cons n (substring key 7 (string-length key))) %unsent)))]
    [("taken-back")
     (set! %unsent (remp (lambda (m) (eqv? (car m) (field "message"))) %unsent))
     (%print "-- taken back\n")]
    [("sent-on") (%print "-- what waited is sent on\n")]
    [("move-asked") (%print "-- summarising the branch left; :stop cancels\n")]
    [("move-failed") (%print "  ! not moved: " (field "why") "\n")]
    [("reply")
     (if shown? (%print "\n") (%print (%text-of (field "parts")) "\n"))
     (set! %asked #f)
     (when (equal? (field "stop") "tool-calls")
       (vector-for-each
         (lambda (p)
           (when (equal? (%field p "type") "tool-call")
             (%print "  * " (%field p "name") " " (%field p "arguments") "\n")))
         (field "parts")))]
    [("ended")
     (set! %questions (remp (lambda (q) (equal? (cdr q) (field "call"))) %questions))
     (%print "  = " (field "outcome") ": " (%first-line (field "text"))
       (let ([images (field "images")]) (if images (format " (~a pictures)" (vector-length images)) "")) "\n")]
    [("failed")
     ;; What the user saw of it, when it was not shown here as it came.
     (let ([text (if (field "parts") (%text-of (field "parts")) "")])
       (unless (or shown? (string=? text "")) (%print text " (cut off)\n")))
     (when shown? (%print "\n") (set! %asked #f))
     (%print "  ! " (field "why") "\n")]
    [("turn-ended") (set! %turn #f) (%print "-- " (field "why") " (" n ")\n")]
    [("setting")
     (if (field "title")
         (%print "-- now called " (field "title") "\n")
         (%print "-- " (if (field "model") (format "model ~a " (%chosen (field "model"))) "")
           (if (field "effort") (format "effort ~a " (%chosen (field "effort"))) "") "from here on (" n ")\n"))]
    [("question")
     (set! %questions (append %questions (list (cons n (field "call")))))
     (%print "? " (field "text") "\n")
     (let ([choices (field "choices")])
       (when choices
         (set! %choices (cons (cons n choices) %choices))
         (do ([i 0 (+ i 1)]) ((= i (vector-length choices)))
           (%print "  " (+ i 1) ". " (vector-ref choices i) "\n"))))]
    [("answer")
     (set! %questions (remp (lambda (q) (eqv? (car q) (field "question"))) %questions))
     (%print "= " (field "text") "\n")]
    [("summary") (%print "-- what came before is summarised (" n ")\n")]
    [("moved")
     (%print "-- back to " (field "to") (if (field "summary") ", with a summary of the branch left" "") " (" n ")\n")]
    [("label")
     (if (field "text")
         (%print "-- " (field "on") " is called " (field "text") "\n")
         (%print "-- " (field "on") " has no name now\n"))]
    [else (void)]))

(define (%chosen value) (if (string=? value "") "as set up" value))

(define (%show-models! models default)
  (vector-for-each
    (lambda (m)
      (define prices (%field m "prices"))
      (%print (if (equal? (%field m "model") default) "* " "  ") (%field m "model")
        (if (number? (%field m "window")) (format "  ~ak" (div (%field m "window") 1000)) "")
        (if (list? prices) (format "  $~a in, $~a out per million" (%field prices "input") (%field prices "output")) "")
        "\n"))
    models))

(define (%show-state! m)
  (%print "model " (let ([model (%field m "model")]) (if (string? model) model "none"))
    ", effort " (let ([effort (%field m "effort")]) (if (string? effort) effort "as the vendor has it"))
    ", " (%field m "spent") " tokens, $" (/ (round (* 10000 (%field m "cost"))) 10000.0) " spent\n")
  (vector-for-each
    (lambda (w)
      (%print "  waits" (if (%field w "held") ", until you send it on" "") ": " (%field w "text") "\n"))
    (%field m "waiting")))

(define (%show-sessions! sessions)
  (vector-for-each
    (lambda (s)
      (%print (if (%field s "busy") "* " "  ") (%field s "session") "  " (or (%field (%field s "about") "title") "")
        (if (> (%field s "asks") 0) "  (asks you)" "") "\n"))
    sessions))

(define (%show! m)
  (when (%field m "answer") (%answered! (%field m "answer")))
  (cond
    [(assoc "was" m)
     => (lambda (was)
          (%print (if (string? (cdr was)) (format "-- ended what held Chai up, of the plugin ~a\n" (cdr was))
                      "(nothing holds Chai up)\n")))]
    [(%field m "notice") => (lambda (text) (%print "  ! " text "\n"))]
    [(%field m "error") => (lambda (text) (%print "  ! " text "\n"))]
    [(%field m "messages")
     => (lambda (texts) (vector-for-each (lambda (text) (%print "  you said: " text "\n")) texts))]
    [(%field m "taken") (%print "(a turn has it already)\n")]
    ;; A piece of a command's output.
    [(%field m "to")
     => (lambda (to)
          (when %looked (set! %positions (cons (cons %looked to) (remp (lambda (p) (equal? (car p) %looked)) %positions))))
          (%print (%field m "text") (if (%field m "done") "" "...\n")))]
    [(and (%field m "answer") (%field m "text")) => (lambda (text) (%print "  taken back: " text "\n"))]
    [(%field m "sessions") => %show-sessions!]
    [(%field m "models") => (lambda (models) (%show-models! models (%field m "default")))]
    [(%field m "spent") (%show-state! m)]
    [(not (equal? (%field m "session") %session)) (void)]
    [(%field m "live")
     => (lambda (text)
          (when (and %asked (= 0 (%field m "at"))) (%print " (cut off)\n"))
          (set! %asked (%field m "asked"))
          (%print text))]
    [(%field m "type")
     => (lambda (type)
          (let ([key (%field m "key")])
            (%show-record! (%field m "n") type (and (string? key) key) (%field m "body")))
          (set! %n (%field m "n")))]))

;; Runs on a thread of its own, as reading the socket waits.
(define (%follow!)
  (let loop ([away? #f])
    (let ([s (guard (c [(i/o-error? c) #f]) (unix-connect (socket-path)))])
      (cond
        [(not s)
         (unless away? (%print "(Chai is not there; waiting for it)\n"))
         (sleep (make-time 'time-duration 50000000 0))
         (loop #t)]
        [else
         (set! %socket s)
         (if %session (%watch!) (%request! '("do" . "list")))
         (%send-again!)
         (guard (c [(or (i/o-error? c) (json-error? c)) (void)])
           (let ([in (socket-input-port s (buffer-mode block) (make-transcoder (utf-8-codec)))])
             (let read ()
               (let ([line (get-line in)]) (unless (eof-object? line) (%show! (string->json line)) (read))))))
         (set! %socket #f)
         (socket-close! s)
         (loop #f)]))))

(define %commands
  "A line is sent as a message to the session that is shown.
  :list                 the sessions
  :open NAME            show the session NAME
  :new NAME [FOLDER]    make a session that works in FOLDER, or in this one, and show it
  :stop                 end the turn
  :then TEXT            send TEXT as a turn of its own after the one that goes on
  :picture FILE [TEXT]  send a picture, with TEXT
  :take-back            take back the last message that no turn has taken
  :send-on              send what waits since a stop
  :waiting              what waits, and what the session has spent
  :answer TEXT          answer the question that waits, or give the number of a choice
  :move NUMBER          go back to the record NUMBER, or to another branch
  :leave NUMBER [WHAT]  the same, with a summary of the branch left; WHAT says what it is to keep
  :name TITLE           give the session another name
  :output CALL          what the call CALL, such as 4.1, has written since you last looked
  :label NUMBER [TEXT]  name a record, or take its name away
  :fork NUMBER NAME     copy the session up to the record NUMBER into NAME
  :make-room [WORDS]    summarise the session; WORDS say what to keep
  :models               the models there are
  :model [NAME]         have the session use the model NAME, or again the one set up
  :effort [LEVEL]       likewise how hard it is to think: none, minimal, low, medium, high, xhigh, max
  :spent                the model and effort of the session, and what it has spent
  :free                 end what holds every session up
  :restart [now]        restart Chai, which reads the configuration again
  :quit                 leave; Chai goes on
")

(define (%new-key) (let ([t (current-time)]) (format "~a.~a.~a" (time-second t) (time-nanosecond t) (get-process-id))))
(define (%of-session! do . fields)
  (if %session
      (apply %request! `("do" . ,do) `("session" . ,%session) `("id" . ,(%new-key)) fields)
      (%print "(open a session first, with :open NAME or :new NAME)\n")))

(define (%words line)
  (let loop ([i 0] [from 0])
    (cond
      [(= i (string-length line)) (if (= i from) '() (list (substring line from i)))]
      [(char=? (string-ref line i) #\space)
       (if (= i from) (loop (+ i 1) (+ i 1)) (cons (substring line from i) (loop (+ i 1) (+ i 1))))]
      [else (loop (+ i 1) from)])))

(define (%folder name)
  (cond
    [(not name) (current-directory)]
    [(char=? (string-ref name 0) #\/) name]
    [(and (>= (string-length name) 2) (string=? (substring name 0 2) "~/"))
     (string-append (getenv "HOME") (substring name 1 (string-length name)))]
    [else (string-append (current-directory) "/" name)]))

;; LINE without its first N words, spaced as it was typed.
(define (%after line n)
  (let loop ([i 0] [n n] [in-word? #f])
    (cond
      [(= i (string-length line)) ""]
      [(char=? (string-ref line i) #\space) (loop (+ i 1) (if in-word? (- n 1) n) #f)]
      [(and (= n 0) (not in-word?)) (substring line i (string-length line))]
      [else (loop (+ i 1) n #t)])))

(define (%picture file)
  (define type
    (let ([ending (string-downcase (path-extension file))])
      (cond
        [(member ending '("jpg" "jpeg")) "image/jpeg"]
        [(member ending '("png" "gif" "webp")) (string-append "image/" ending)]
        [else (errorf #f "~a is no png, jpeg, gif or webp file" file)])))
  (define bytes (call-with-port (open-file-input-port file) get-bytevector-all))
  `(("type" . ,type) ("data" . ,(base64 (if (eof-object? bytes) (make-bytevector 0) bytes)))))

(define (%command! line)
  (define words (%words line))
  (define (record w) (let ([n (string->number w)]) (and n (fixnum? n) (>= n 0) n)))
  (define arguments (cdr words))
  (define (usage) (%print %commands))
  (case (car words)
    [(":list") (%request! '("do" . "list"))]
    [(":open") (if (= (length arguments) 1) (%show-session! (car arguments)) (usage))]
    [(":new")
     (if (<= 1 (length arguments) 2)
         (let ([id (car arguments)])
           (%request! '("do" . "create") `("session" . ,id)
             `("about" ("folder" . ,(%folder (and (pair? (cdr arguments)) (cadr arguments))))))
           (%show-session! id))
         (usage))]
    [(":stop") (%of-session! "stop" `("turn" . ,(or %turn 'null)))]
    [(":answer")
     (cond
       [(null? %questions) (%print "(nothing is asked)\n")]
       [(null? arguments) (usage)]
       [else
        (let* ([text (%after line 1)] [picked (record text)]
               [choices (cond [(assv (caar %questions) %choices) => cdr] [else '#()])])
          (%of-session! "answer" `("question" . ,(caar %questions))
            `("text" . ,(if (and picked (<= 1 picked (vector-length choices))) (vector-ref choices (- picked 1)) text))))])]
    [(":then")
     (if (null? arguments) (usage) (%of-session! "send" `("text" . ,(%after line 1)) '("when" . "after")))]
    [(":picture")
     (if (null? arguments)
         (usage)
         (%of-session! "send" `("text" . ,(%after line 2)) `("images" . ,(vector (%picture (%folder (car arguments)))))))]
    [(":take-back")
     (if (null? %unsent)
         (%print "(nothing waits)\n")
         (%of-session! "take-back" `("message" . ,(cdar %unsent))))]
    [(":send-on") (%of-session! "send-on")]
    [(":leave")
     (let ([to (and (pair? arguments) (record (car arguments)))])
       (if to
           (apply %of-session! "move" `("from" . ,%end) `("to" . ,to) '("summary" . #t)
             (if (null? (cdr arguments)) '() `(("instructions" . ,(%after line 2)))))
           (usage)))]
    [(":name") (if (null? arguments) (usage) (%of-session! "name" `("title" . ,(%after line 1))))]
    [(":output")
     (cond
       [(not (and %session (= (length arguments) 1))) (usage)]
       [else
        (set! %looked (car arguments))
        (%request! '("do" . "output") `("session" . ,%session) `("call" . ,%looked)
          `("from" . ,(cond [(assoc %looked %positions) => cdr] [else 0])))])]
    [(":move")
     (let ([to (and (= (length arguments) 1) (record (car arguments)))])
       (if to (%of-session! "move" `("from" . ,%end) `("to" . ,to)) (usage)))]
    [(":label")
     (let ([on (and (pair? arguments) (record (car arguments)))])
       (if on
           (%of-session! "label" `("on" . ,on) `("text" . ,(if (null? (cdr arguments)) 'null (%after line 2))))
           (usage)))]
    [(":fork")
     (let ([at (and (= (length arguments) 2) (record (car arguments)))])
       (if at (%of-session! "fork" `("at" . ,at) `("new" . ,(cadr arguments))) (usage)))]
    [(":make-room") (%of-session! "make-room" `("words" . ,(%after line 1)))]
    [(":models") (%request! '("do" . "models"))]
    [(":model")
     (if (<= (length arguments) 1)
         (%of-session! "set" `("model" . ,(if (null? arguments) "" (car arguments))))
         (usage))]
    [(":effort")
     (if (<= (length arguments) 1)
         (%of-session! "set" `("effort" . ,(if (null? arguments) "" (car arguments))))
         (usage))]
    [(":spent" ":waiting")
     (if %session
         (%request! '("do" . "state") `("session" . ,%session))
         (%print "(open a session first, with :open NAME or :new NAME)\n"))]
    [(":free") (%request! '("do" . "free"))]
    [(":restart") (%request! '("do" . "restart") `("now" . ,(equal? arguments '("now"))))]
    [(":quit") (exit 0)]
    [else (usage)]))

(define (%line! line)
  (cond
    [(string=? line "") (void)]
    [(char=? (string-ref line 0) #\:) (%command! line)]
    [else (%of-session! "send" `("text" . ,line))]))

(define (run arguments)
  "Shows the session named by ARGUMENTS, or the sessions, and sends what is typed. Starts Chai first when it does not
run."
  (unless (<= (length arguments) 1) (errorf #f "one session at most: chai [SESSION]"))
  (let-values ([(state holder) (server/start:probe 5)])
    (when (eq? state 'none) (%print "(starting Chai)\n")))
  (server/start:start!)
  ;; A read of Chez's console port keeps every other thread from collecting for as long as it waits.
  (let ([typed (open-fd-input-port 0 (buffer-mode block) (make-transcoder (utf-8-codec)))])
    (set! %session (and (pair? arguments) (car arguments)))
    (unless %session (%print "(:new NAME makes a session here, :open NAME shows one, :quit leaves)\n"))
    ;; An exit would wait for the threads, and they for what never comes.
    (on-exit (lambda () (flush-output-port (current-output-port)) (abort 0)))
    (fork-task (lambda (restore) (%follow!)))
    (fork-task
      (lambda (restore)
        ;; What is typed before the first connection waits in the terminal.
        (let wait () (unless %socket (sleep (make-time 'time-duration 10000000 0)) (wait)))
        (let loop ()
          (let ([line (get-line typed)])
            (cond
              [(eof-object? line) (exit 0)]
              [else
               (guard (c [(not (cancelled? c)) (%print "  ! " (condition-text c) "\n")]) (%line! line))
               (loop)])))))
    (suspend (lambda (resume) (void)))))
