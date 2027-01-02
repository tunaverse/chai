#!chai
(plugin server)
(import (chai) (sessions) (sessions places) (sessions conditions) (models) (tools) (skills) (hooks) (plugins) (tables)
        (timers) (json) (net) (net unix) (only (ai image) image-problem)
        (prefix (sessions state) state:))

;; docs/protocol.md has what a client sends and gets.

;; queue: what is to be sent, latest first. watches: what is sent of each session. changed: the ids of those to look at.
(define-record-type (%client %make-client %client?) (nongenerative) (sealed #t)
  (fields socket mutex wake (mutable queue) (mutable watches) (mutable changed) (mutable gone?)))
(define-record-type (%watch %make-watch %watch?) (nongenerative) (sealed #t)
  (fields session (mutable n) (mutable asked) (mutable pieces)))

(define %mutex (make-mutex))
(define %clients '())
(define (%all-clients) (with-mutex %mutex %clients))

(define (%wake! c change!)
  (with-mutex (%client-mutex c) (change!) (condition-signal (%client-wake c))))
(define (%send! c message) (%wake! c (lambda () (%client-queue-set! c (cons message (%client-queue c))))))

(define (%transmit! c message)
  (socket-send (%client-socket c)
    (call-with-bytevector-output-port (lambda (out) (json-write message out) (put-u8 out 10)))
    20))

;; What a vendor wants back with its parts means nothing to a client.
(define (%shown body)
  (define (plain object) (remp (lambda (field) (string=? (car field) "vendor-data")) object))
  (map (lambda (field)
         (cond
           [(string=? (car field) "parts") (cons "parts" (vector-map plain (cdr field)))]
           [(string=? (car field) "usage") (cons "usage" (plain (cdr field)))]
           [else field]))
    (plain body)))

;; What a client is told is read from the session at that moment, from where the client is, so nothing can be told twice
;; or left out, and a slow client holds up nobody.
(define (%tell! c w)
  (define s (%watch-session w))
  (define id (sessions:id s))
  (for-each
    (lambda (r)
      (%transmit! c `(("session" . ,id) ("n" . ,(vector-ref r 0)) ("type" . ,(vector-ref r 1))
                      ("key" . ,(or (vector-ref r 2) 'null)) ("time" . ,(vector-ref r 3))
                      ,@(if (vector-ref r 5) `(("copied" . ,(vector-ref r 5))) '())
                      ("body" . ,(%shown (vector-ref r 4)))))
      (%watch-n-set! w (vector-ref r 0)))
    (sessions:records id (%watch-n w)))
  (let-values ([(asked pieces at text) (sessions:live s (%watch-asked w) (%watch-pieces w))])
    (cond
      [(not asked) (void)]
      [(> asked (%watch-n w)) (%tell! c w)]
      [(not (string=? text ""))
       (%transmit! c `(("session" . ,id) ("asked" . ,asked) ("at" . ,at) ("live" . ,text)))
       (%watch-asked-set! w asked)
       (%watch-pieces-set! w pieces)])))

(define (%write-to! c)
  (let loop ()
    (let-values ([(queue watches)
                  (with-mutex (%client-mutex c)
                    (let wait ()
                      (when (and (null? (%client-queue c)) (null? (%client-changed c)) (not (%client-gone? c)))
                        (condition-wait (%client-wake c) (%client-mutex c))
                        (wait)))
                    (let ([queue (reverse (%client-queue c))]
                          [watches (map cdr (filter (lambda (w) (member (car w) (%client-changed c)))
                                              (%client-watches c)))])
                      (%client-queue-set! c '())
                      (%client-changed-set! c '())
                      (values queue watches)))])
      (unless (%client-gone? c)
        (for-each (lambda (m) (%transmit! c m)) queue)
        (for-each (lambda (w) (%tell! c w)) watches)
        (loop)))))

(define (%on-main thunk)
  (let-values ([(how detail) (join-task (spawn-task (lambda (restore) (hold-raise thunk))))])
    (unless (eq? how 'returned) (errorf #f "the request was not carried out"))
    (held-value (car detail))))

(define (%open id) (%on-main (lambda () (sessions:open id))))

;; Of what the user said and goes back to before, for him to change: the texts, and the pictures of each.
(define (%messages-before id n)
  (define all (sessions:records id 0))
  (define (of-type? type) (lambda (r) (string=? (vector-ref r 1) type)))
  (define (takes r) (vector->list (state:ref (vector-ref r 4) "takes")))
  (let ([asked (find (lambda (r) (memv n (takes r))) (filter (of-type? "asked") all))])
    (let ([said (if asked
                    (filter (lambda (r)
                              (and (memv (vector-ref r 0) (takes asked))
                                   (string=? (state:ref (vector-ref r 4) "from") "user")))
                      (filter (of-type? "message") all))
                    '())])
      (values (list->vector (map (lambda (r) (state:ref (vector-ref r 4) "text")) said))
        (list->vector (map (lambda (r) (state:ref (vector-ref r 4) "images" '#())) said))))))

(define (%count? x) (and (fixnum? x) (fx>= x 0)))
(define (%turn? x) (or (eq? x 'null) (%count? x)))
(define (%object? x) (and (list? x) (for-all pair? x)))

(define (%need request name ok?)
  (let ([found (assoc name request)])
    (unless (and found (ok? (cdr found))) (errorf #f "the request needs ~a" name))
    (cdr found)))
(define (%may request name ok? default)
  (let ([found (assoc name request)])
    (if (or (not found) (eq? (cdr found) 'null)) default (%need request name ok?))))

;; The bytes that TEXT gives in base64.
(define (%decoded text)
  (define (value c)
    (cond
      [(char<=? #\A c #\Z) (- (char->integer c) 65)]
      [(char<=? #\a c #\z) (- (char->integer c) 71)]
      [(char<=? #\0 c #\9) (+ (char->integer c) 4)]
      [(char=? c #\+) 62]
      [(char=? c #\/) 63]
      [else (errorf #f "the data of a picture is not base64")]))
  (call-with-bytevector-output-port
    (lambda (out)
      (let loop ([i 0] [bits 0] [count 0])
        (unless (= i (string-length text))
          (let ([c (string-ref text i)])
            (cond
              [(or (char=? c #\=) (char-whitespace? c)) (loop (+ i 1) bits count)]
              [else
               (let ([bits (+ (* 64 bits) (value c))] [count (+ count 6)])
                 (if (>= count 8)
                     (let ([left (- count 8)])
                       (put-u8 out (fxsrl bits left))
                       (loop (+ i 1) (fxand bits (- (fxsll 1 left) 1)) left))
                     (loop (+ i 1) bits count)))])))))))

;; The pictures of a request, checked, as sessions:send! takes them.
(define (%pictures request)
  (map (lambda (p)
         (let* ([type (%need p "type" string?)] [bytes (%decoded (%need p "data" string?))])
           (cond [(image-problem type bytes) => (lambda (why) (errorf #f "the picture ~a" why))])
           `(("type" . ,type) ("data" . ,bytes))))
    (vector->list (%may request "images" (lambda (v) (and (vector? v) (for-all %object? (vector->list v)))) '#()))))

(define (%client-id key)
  (if (and (string? key) (> (string-length key) 7) (string=? (substring key 0 7) "client:"))
      (substring key 7 (string-length key))
      'null))

(define (%waiting s)
  (map (lambda (w)
         (define (of name) (cdr (assoc name w)))
         `(("id" . ,(%client-id (of "key"))) ("n" . ,(of "n")) ("from" . ,(of "from")) ("text" . ,(of "text"))
           ("images" . ,(of "images")) ("after" . ,(of "after")) ("held" . ,(of "held"))))
    (sessions:waiting s)))

(define (%call-id? x)
  (and (string? x) (> (string-length x) 0)
       (for-all (lambda (c) (or (char<=? #\0 c #\9) (char=? c #\.))) (string->list x))
       (not (char=? (string-ref x 0) #\.))
       (let loop ([i 1])
         (or (= i (string-length x))
             (and (not (and (char=? (string-ref x i) #\.) (char=? (string-ref x (- i 1)) #\.))) (loop (+ i 1)))))))

(define (%state id)
  (let* ([s (%open id)] [now (sessions:state s)])
    `(("n" . ,(state:state-n now)) ("end" . ,(state:end-of now)) ("turn" . ,(or (state:state-turn now) 'null))
      ("step" . ,(symbol->string (car (sessions:next-step s)))) ("spent" . ,(state:state-spent now))
      ("tokens" . ,(or (state:tokens now) 'null)) ("cost" . ,(state:state-cost now))
      ("model" . ,(or (models:name-of s) 'null)) ("effort" . ,(or (models:effort-of s) 'null))
      ("inbox" . ,(list->vector (map state:message-n (state:state-inbox now))))
      ("waiting" . ,(list->vector (%waiting s)))
      ("moving" . ,(let ([move (sessions:moving s)]) (if move `(("to" . ,(cdr (assoc "to" move)))) 'null)))
      ("pictures" . ,(models:takes-pictures s))
      ("background" . ,(list->vector (map state:call-id (state:state-background now))))
      ("labels" . ,(list->vector (map (lambda (l) `(("on" . ,(car l)) ("text" . ,(cdr l)))) (state:state-labels now))))
      ("questions" . ,(list->vector
                        (map (lambda (q)
                               `(("n" . ,(state:question-n q)) ("call" . ,(state:question-call q))
                                 ("text" . ,(state:question-text q))
                                 ("choices" . ,(or (state:question-choices q) '#()))))
                             (remp state:question-answer (state:state-questions now))))))))

;;; Sign-ins

;; One that goes on, in a task of its own, for the connection that asked for it and for no other. ended is why it is to
;; end, or #f: what the vendor's procedure waits with, and what saves its account, raise from then on.
(define-record-type (%signing %make-signing %signing?) (nongenerative) (sealed #t)
  (fields client number vendor account mutex (mutable ended) (mutable pasted)))

;; Under %mutex.
(define %signings '())

(define (%signings-where ok?) (with-mutex %mutex (filter ok? %signings)))

(define (%of-account? vendor account)
  (lambda (s) (and (string=? (%signing-vendor s) vendor) (string=? (%signing-account s) account))))

;; An account that is being saved is saved before this returns.
(define (%end! s why)
  (with-mutex (%signing-mutex s) (unless (%signing-ended s) (%signing-ended-set! s why))))

(define (%unless-ended! s) (when (%signing-ended s) (error #f (%signing-ended s))))

(define (%pasted s)
  (sleep (make-time 'time-duration 100000000 0))
  (with-mutex (%signing-mutex s)
    (%unless-ended! s)
    (let ([lines (%signing-pasted s)])
      (and (pair? lines) (begin (%signing-pasted-set! s (cdr lines)) (car lines))))))

(define (%keep! s save)
  (with-mutex (%signing-mutex s) (%unless-ended! s) (save)))

;; An assertion's irritants are the values that were wrong, which may be a token or what the user pasted.
(define (%why vendor c)
  (cond
    [(assertion-violation? c)
     (report-warning 'server "signing in to or out of ~a: ~a~a" vendor
       (if (who-condition? c) (format "~a: " (condition-who c)) "")
       (if (message-condition? c) (condition-message c) "an assertion failed"))
     "the vendor's plugin failed; Chai's log says where"]
    [else (condition-text c)]))

(define (%page page)
  (unless (and (list? page) (for-all pair? page) (assoc "address" page))
    (assertion-violation 'models:sign-in "the page to show needs an address"))
  (filter (lambda (field) (and (member (car field) '("address" "code" "paste" "note")) (string? (cdr field)))) page))

(define (%sign-in! s procedure)
  (define (tell fields) (%send! (%signing-client s) (cons (cons "sign-in" (%signing-number s)) fields)))
  (let ([outcome
          (guard (c [#t `(("failed" . ,(or (%signing-ended s) (%why (%signing-vendor s) c))))])
            (let ([who (procedure (%signing-account s)
                         (lambda (page) (%unless-ended! s) (tell (%page page)))
                         (lambda () (%pasted s))
                         (lambda (why) (tell `(("wrong" . ,why))))
                         (lambda (save) (%keep! s save)))])
              `(("done" . #t) ,@(if (string? who) `(("as" . ,who)) '()))))])
    (with-mutex %mutex (set! %signings (remq s %signings)))
    (tell outcome)))

(define (%sign-in-of vendor)
  (or (tables:ref models:sign-ins vendor #f) (errorf #f "no plugin signs in to the vendor ~a" vendor)))

;; A vendor that fails to list its accounts hides no other vendor.
(define (%vendors)
  (list->vector
    (map (lambda (entry)
           (let ([v (cdr entry)])
             `(("vendor" . ,(car entry))
               ("label" . ,(models:sign-in-label v))
               ("usage" . ,(or (models:sign-in-usage v) 'null))
               ("accounts" . ,(list->vector
                                (guard (c [(not (cancelled? c)) (%why (car entry) c) '()])
                                  ((models:sign-in-accounts v))))))))
      (tables:entries models:sign-ins))))

(define (%do c request)
  (define (request-number) (let ([n (assoc "number" request)]) (if n (cdr n) 'null)))
  (define (session) (%need request "session" string?))
  ;; Apart from the keys that Chai and its plugins give their own records.
  (define (key) (string-append "client:" (%need request "id" string?)))
  (define (text) (%need request "text" string?))
  (define (number name) (%need request name %count?))
  (case (%need request "do" string?)
    ;; By way of the main thread, which serves every session, so that only a Chai that works answers.
    [("hello") (%on-main (lambda () '()))]
    [("list")
     `(("sessions" . ,(list->vector
          (map (lambda (r)
                 `(("session" . ,(vector-ref r 0)) ("parent" . ,(or (vector-ref r 1) 'null))
                   ("busy" . ,(vector-ref r 2))
                   ("asks" . ,(vector-ref r 4)) ("about" . ,(vector-ref r 3))))
               (sessions:all)))))]
    [("create") (sessions:create! (session) (%need request "about" %object?)) '()]
    [("watch")
     (let* ([id (session)] [w (%make-watch (%open id) (%may request "after" %count? 0) #f 0)])
       (%wake! c (lambda ()
         (%client-watches-set! c (cons (cons id w) (remp (lambda (w) (string=? (car w) id)) (%client-watches c))))
         (%client-changed-set! c (cons id (%client-changed c)))))
       '())]
    [("send")
     (let ([after? (string=? (%may request "when" (lambda (w) (member w '("now" "after"))) "now") "after")]
           [pictures (%pictures request)])
       (sessions:send! (session) (key) "user" (text) #f pictures after?)
       '())]
    [("take-back")
     (let ([body (sessions:take-back! (session) (key) (string-append "client:" (%need request "message" string?)))])
       (if body
           `(("text" . ,(state:ref body "text")) ("images" . ,(state:ref body "images" '#())))
           '(("taken" . #t))))]
    [("send-on")
     (let ([message (%may request "message" string? #f)])
       (sessions:send-on! (session) (key) (and message (string-append "client:" message)))
       '())]
    [("name") (sessions:name! (session) (key) (%need request "title" string?)) '()]
    [("output")
     (let* ([id (session)] [call (%need request "call" %call-id?)] [from (%may request "from" %count? 0)]
            [s (%open id)])
       (or (tools:output id call from)
           ;; One that has only just begun has written nothing yet.
           (and (exists (lambda (c) (string=? (state:call-id c) call))
                  (append (sessions:open-calls s) (sessions:background s)))
                `(("text" . "") ("from" . 0) ("to" . 0) ("done" . #f)))
           (errorf #f "nothing is kept of what ~a wrote" call)))]
    [("stop")
     (let* ([turn (%need request "turn" %turn?)] [id (session)]
            [stopped? (sessions:stop! id (key) (if (eq? turn 'null) #f turn))])
       `(("stopped" . ,stopped?)
         ("waiting" . ,(list->vector
                         (map (lambda (w) (cdr (assoc "id" w)))
                           (filter (lambda (w) (cdr (assoc "held" w))) (%waiting (%open id))))))))]
    [("state") (%state (session))]
    [("accounts") `(("vendors" . ,(%vendors)))]
    [("sign-in")
     (let* ([vendor (%need request "vendor" string?)]
            [account (%may request "account" string? "default")]
            [procedure (models:sign-in-procedure (%sign-in-of vendor))]
            [s (%make-signing c (request-number) vendor account (make-mutex) #f '())]
            [others (with-mutex %mutex
                      (let ([others (filter (%of-account? vendor account) %signings)])
                        (set! %signings (cons s %signings))
                        others))])
       (for-each (lambda (o) (%end! o "another sign-in to this account was begun")) others)
       (fork-task (lambda (restore) (%sign-in! s procedure)))
       '())]
    [("sign-in-answer")
     (let* ([number (%need request "sign-in" %count?)]
            [cancel? (%may request "cancel" boolean? #f)]
            [text (and (not cancel?) (%need request "text" string?))]
            [found (%signings-where (lambda (s) (and (eq? (%signing-client s) c) (eqv? (%signing-number s) number))))])
       (cond
         [cancel? (for-each (lambda (s) (%end! s "cancelled")) found)]
         [(null? found) (errorf #f "that sign-in is over")]
         [else
          (let ([s (car found)])
            (with-mutex (%signing-mutex s) (%signing-pasted-set! s (append (%signing-pasted s) (list text)))))])
       '())]
    [("sign-out")
     (let* ([vendor (%need request "vendor" string?)]
            [account (%need request "account" string?)]
            [procedure (models:sign-out-procedure (%sign-in-of vendor))]
            [number (request-number)])
       (for-each (lambda (s) (%end! s "the account was signed out of"))
         (%signings-where (%of-account? vendor account)))
       (fork-task
         (lambda (restore)
           (%send! c
             (cons (cons "sign-out" number)
               (guard (c1 [#t `(("failed" . ,(%why vendor c1)))])
                 (let ([confirmed (procedure account)])
                   `(("done" . #t) ,@(if (string? confirmed) `(("unconfirmed" . ,confirmed)) '()))))))))
       '())]
    [("models")
     (%on-main (lambda () `(("models" . ,(list->vector (models:catalog))) ("default" . ,(or (models:model) 'null)))))]
    [("commands")
     ;; A client completes a command before it has made the session, with its first message.
     (let ([folder (%may request "folder" (lambda (f) (and (string? f) (> (string-length f) 0) (char=? (string-ref f 0) #\/))) #f)])
       `(("commands" . ,(list->vector (skills:commands (or folder (sessions:about (%open (session)) "folder")))))))]
    [("set")
     (let ([id (session)] [model (%may request "model" string? #f)] [effort (%may request "effort" string? #f)])
       (%on-main (lambda () (models:check-choice model effort)))
       (sessions:choose! id (key) model effort)
       '())]
    [("tree")
     (let ([nodes (sessions:tree (session))])
       `(("nodes" . ,(list->vector (map (lambda (p) (vector (car p) (or (cdr p) 'null))) nodes)))))]
    [("move")
     (let* ([id (session)] [to (number "to")] [instructions (%may request "instructions" string? #f)]
            [summarise? (or (%may request "summary" boolean? #f) (and instructions #t))]
            [s (%open id)]
            [place (sessions:move! s (key) (number "from") to summarise? instructions)])
       (let-values ([(texts pictures) (%messages-before id to)])
         `(("place" . ,place) ("messages" . ,texts) ("images" . ,pictures)
           ("summarising" . ,(and (sessions:moving s) #t)))))]
    [("label") (sessions:label! (session) (key) (number "on") (%may request "text" string? #f)) '()]
    [("fork")
     (let ([id (session)] [at (number "at")])
       (sessions:fork! id at (%need request "new" string?))
       (let-values ([(texts pictures) (%messages-before id at)])
         `(("messages" . ,texts) ("images" . ,pictures))))]
    [("make-room") (sessions:want-room! (session) (key) (%may request "words" string? "")) '()]
    [("answer") (sessions:answer! (session) (number "question") (text)) '()]
    [("stop-call")
     (let ([id (session)] [wanted (%need request "call" string?)])
       (%on-main (lambda ()
         (let* ([s (sessions:open id)]
                [call (find (lambda (x) (string=? (state:call-id x) wanted))
                        (append (sessions:open-calls s) (sessions:background s)))])
           (when call (tools:stop! s call))
           `(("found" . ,(and call #t)))))))]
    [("free") (let ([held (%free-main-thread!)]) `(("was" . ,(if held (format "~a" held) 'null))))]
    [("restart")
     (if (%may request "now" boolean? #f) (restart) (spawn-task (lambda (restore) (models:finish! 60) (restart))))
     '()]
    [("quit")
     (if (%may request "now" boolean? #f) (exit) (spawn-task (lambda (restore) (models:finish! 60) (exit))))
     '()]
    [else (errorf #f "there is no request ~s" (cdr (assoc "do" request)))]))

(define (%serve! c)
  (define in
    (socket-input-port (%client-socket c) (buffer-mode block) (make-transcoder (utf-8-codec) (eol-style none))))
  (define (gone!) (%wake! c (lambda () (%client-gone?-set! c #t))) (socket-shutdown! (%client-socket c)))
  (define writing (fork-task (lambda (restore) (guard (c1 [(i/o-error? c1) (gone!)]) (%write-to! c)))))
  (with-mutex %mutex (set! %clients (cons c %clients)))
  (let ([trouble (sessions:trouble)])
    (when trouble (%send! c `(("notice" . ,(format "what is done cannot be saved yet: ~a" trouble))))))
  (guard (c1 [(or (i/o-error? c1) (json-error? c1)) (void)])
    (let loop ()
      (let ([line (get-line in)])
        (unless (eof-object? line)
          (let ([request (string->json line)])
            ;; Whoever sends something else speaks another protocol, and its connection ends.
            (when (%object? request)
              (%send! c `(("answer" . ,(let ([n (assoc "number" request)]) (if n (cdr n) 'null)))
                          ,@(guard (c1 [(not (cancelled? c1)) `(("error" . ,(condition-text c1)))])
                              (%do c request))))
              (loop)))))))
  (with-mutex %mutex (set! %clients (remq c %clients)))
  (for-each (lambda (s) (%end! s "the connection ended")) (%signings-where (lambda (s) (eq? (%signing-client s) c))))
  (gone!)
  (join-task writing)
  (close-port in)
  (socket-close! (%client-socket c)))

;;; What the user is told of plugins that go wrong

;; SESSION is the id of the one it is about and ASKS the number of the question it tells of, or #f.
(define (%notice text session asks)
  (let ([notice `(("notice" . ,text) ,@(if session `(("session" . ,session)) '()) ,@(if asks `(("asks" . ,asks)) '()))])
    (for-each (lambda (c) (%send! c notice)) (%all-clients))))

(define (tell-user! text)
  "Tells every client TEXT, as about the session whose work this is, if it is one's."
  (%notice text (sessions:acting) #f))

(define (%tell-report next c)
  (next c)
  (tell-user! (format "~a: ~a" (report-owner) (condition-text c))))

;; The main thread serves every session, and only another thread can see that code on it does not end. tick runs in that
;; code, so it knows whose it is.
(define %looking? #f)
(define %seen #f)
(define (%main-thread-holder)
  (set! %seen #f)
  (set! %looking? #t)
  (sleep (make-time 'time-duration 100000000 0))
  %seen)

;; Gives a procedure that says whether the main thread has run a task made now.
(define (%probe!)
  (define answered? #f)
  (spawn-task (lambda (restore) (set! answered? #t)))
  (lambda () answered?))

;; Ends what has held the main thread for a second, and gives the plugin whose code it is, or #f when nothing holds it.
(define (%free-main-thread!)
  (define answered? (%probe!))
  ;; By the clock: a system can make a sleep of a thread in the background many times as long as asked.
  (let ([end (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 1))])
    (let wait ()
      (when (and (not (answered?)) (time<? (current-time 'time-monotonic) end))
        (sleep (make-time 'time-duration 20000000 0))
        (wait))))
  (and (not (answered?))
       (let ([held (%main-thread-holder)])
         (cond
           [(answered?) #f]
           [(and held (car held))
            (cancel-task (car held) 'freed)
            (fork-task
              (lambda (restore)
                (sleep (make-time 'time-duration 0 2))
                (when (memq (car held) (live-tasks)) (stop-task (car held)))))
            (cdr held)]
           [else (errorf #f "a foreign call holds up every session; only a restart ends it")]))))

(define %second (make-time 'time-duration 0 1))
(define %watching
  (fork-task
    (lambda (restore)
      (let loop ()
        (let ([answered? #f])
          (spawn-task (lambda (restore) (set! answered? #t)))
          (sleep %second)
          (unless answered?
            (let ([held (%main-thread-holder)])
              (unless answered?
                (tell-user!
                  (if held
                      (format "the plugin ~a holds up every session" (cdr held))
                      "a foreign call holds up every session")))))
          (let wait () (unless answered? (sleep %second) (wait)))
          (loop))))))

(define %listener #f)
(define %closing? #f)

;; A connection that cannot be taken, as when there are too many open files, ends no listening.
(define (%accept!)
  (let loop ([told? #f])
    (let ([s (guard (c [(socket-error? c) (unless (or told? %closing?) (report c)) #f])
               (socket-accept %listener))])
      (cond
        [s
         (fork-task (lambda (restore) (%serve! (%make-client s (make-mutex) (make-condition) '() '() '() #f))))
         (loop #f)]
        [(not %closing?)
         (sleep (make-time 'time-duration 100000000 0))
         (loop #t)]))))

(define (%listen!)
  (define path (socket-path))
  (guard (c [(i/o-error? c)
             (let ([why (format "cannot listen on ~a: ~a" path (condition-text c))])
               (report-warning 'server "~a" why)
               (call-with-output-file (string-append (data-folder) "/refused") (lambda (out) (put-string out why)) 'replace)
               (exit 1))])
    ;; Only one Chai at a time gets this far, so a file there is one that an earlier Chai left.
    (when (file-exists? path) (delete-file path))
    (let ([s (make-unix-socket (unix-socket-type stream))])
      (unix-socket-bind! s path)
      (chmod path #o600)
      (socket-listen! s)
      (set! %listener s)))
  (fork-task (lambda (restore) (%accept!))))

(hooks:add! sessions:changed
  (lambda (s)
    (for-each
      (lambda (c)
        (when (assoc (sessions:id s) (%client-watches c))
          (%wake! c
            (lambda ()
              (unless (member (sessions:id s) (%client-changed c))
                (%client-changed-set! c (cons (sessions:id s) (%client-changed c))))))))
      (%all-clients))))
(advice-add! sessions:kept?
  (lambda (next s)
    (or (next s) (and (exists (lambda (c) (assoc (sessions:id s) (%client-watches c))) (%all-clients)) #t))))
(hooks:add! tools:asking
  (lambda (s text n) (%notice (format "~a asks: ~a" (sessions:id s) text) (sessions:id s) n)))
(advice-add! report %tell-report)
(advice-add! tick
  (lambda (next)
    (next)
    (when %looking? (set! %seen (cons (current-task) (current-owner))) (set! %looking? #f))))
;; A command of an agent can read the environment and the memory of this process, with the vendors' keys in them, unless
;; the system keeps them from it.
(when (memq (machine-type) '(a6le ta6le arm64le tarm64le))
  (load-shared-object #f)
  ((foreign-procedure (__varargs_after 1) "prctl" (int unsigned-long unsigned-long unsigned-long unsigned-long) int)
    4 0 0 0 0))
;; A client comes only once every plugin is there, so that none of its requests finds a tool missing.
(advice-add! plugins:configuration-loaded (lambda (next) (next) (%listen!)))
(on-exit
  (lambda ()
    ;; A restart is in the same process, where a listener that a sign-in did not close would stay open.
    (for-each (lambda (s) (%end! s "Chai is ending")) (%signings-where (lambda (s) #t)))
    (let wait ([left 40])
      (when (and (pair? (%signings-where (lambda (s) #t))) (> left 0))
        (timers:sleep 1/20)
        (wait (- left 1))))
    ;; macOS goes on accepting on a listener that was shut down, until it is closed.
    (when %listener
      (set! %closing? #t)
      (delete-file (socket-path))
      (socket-shutdown! %listener))
    (for-each (lambda (c) (socket-shutdown! (%client-socket c))) (%all-clients))))
