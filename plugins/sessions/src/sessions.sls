#!chai
(plugin sessions)
(import (chai) (hooks) (timers) (options) (plugins) (json) (digest) (sessions places) (sessions database)
        (sessions memory) (sessions conditions) (prefix (sessions state) state:))

(define folder (data-folder))

(options:define-option seconds-kept 300 (lambda (v) (and (real? v) (> v 0)))
  "Seconds after which a session that is at rest and that nobody watches is taken out of memory. It comes back when it is
wanted.")

(define (id s) (sessions/memory:id s))
(define (state s) (sessions/memory:state s))
(define (number s) (state:state-n (state s)))
(define about
  (case-lambda
    [(s name) (about s name #f)]
    [(s name default) (state:ref (state:state-about (state s)) name default)]))
(define (next-step s)
  "What S does next, for its loop: (rest), (ask), (run call ...), (stop call ...), (make-room) or (end WHY)."
  (state:next-step (state s)))
(define (stopping? s) (state:state-stopping? (state s)))
(define (items s)
  "What the model is shown, oldest first: pairs of the number of the record it came with and an alist with role and
text."
  (state:items (state s)))
(define (tokens s)
  "How many tokens the vendor counted up to the last reply, or #f after a summary."
  (state:tokens (state s)))
(define (wanted s) "What the user said when he asked for room, or #f." (state:wanted (state s)))
(define (open-calls s) (state:open-calls (state s)))
(define (background s) (state:state-background (state s)))
(define (asked s) (state:state-asked (state s)))
(define (failure s) (state:state-failure (state s)))
(define (too-long? s) "Whether the request that failed was too long for the model." (state:state-long? (state s)))
(define (model s) "The model that the user chose for S, or #f." (state:state-model (state s)))
(define (effort s) "The effort that the user chose for S, or #f." (state:state-effort (state s)))
(define (last-text s)
  (let ([reply (find (lambda (item) (string=? (state:ref (cdr item) "role") "assistant")) (reverse (items s)))])
    (if reply (state:ref (cdr reply) "text") "")))

(define (records id after)
  "The records of the session ID after number AFTER: vectors of number, type, key or #f, time, body, and when it was
copied into the session or #f."
  (sessions/database:records id after))
(define (children id) (sessions/database:children id))
(define (expected? id)
  "Whether the session ID will end another turn without being asked to: it works, or waits for commands or agents that
do."
  (sessions/database:expected? id))
(define (all)
  "Every session, the last active first: vectors of id, parent or #f, whether it is busy, what it was made with, and how
many questions wait for the user."
  (sessions/database:all))

(define (open id)
  "The session ID. Call it in a task of the main thread."
  (sessions/memory:open id))
(define (touch! s) "Lets whoever waits for the session S look again." (sessions/memory:touch! s))
(define (wait-until s ready?)
  "Pauses the current task until READY? gives true. It is asked again after each change of the session S."
  (sessions/memory:wait-until s ready?))
(define (wait-for-work s) (wait-until s (lambda () (not (eq? (car (next-step s)) 'rest)))))
(define (show! s asked text)
  "Shows TEXT as the next piece of the reply to the request ASKED, unless the session waits for another by now."
  (sessions/memory:show! s asked text))
(define (show-anew! s asked)
  "Forgets the pieces of the reply to the request ASKED, which is asked for again."
  (sessions/memory:show-anew! s asked))
(define (live s asked seen)
  "The reply that comes in: its request's number, how many pieces there have been, how many came before the text since it
was last begun anew, and the text of those after the first SEEN, or of all when ASKED is another request."
  (sessions/memory:live s asked seen))

(hooks:define-hook opened
  "Called with a session once it is in memory, before anything is done for it. Its scope is current.")
(hooks:define-hook changed
  "Called with a session after a record of it was saved, on the main thread, and when more of a reply came in, on the
thread that receives it.")

(define (drive s)
  "Does what a session has to do, for as long as Chai runs. A loop is an override of this."
  (report-warning 'sessions "no plugin drives sessions, so ~a stays as it is" (id s)))

(define (%optional name value) (if value (list (cons name value)) '()))
(define (%check-id! id) (unless (sessions/database:valid-id? id) (errorf #f "~s cannot name a session" id)))

(define (trouble)
  "Why what has to be saved cannot be, or #f."
  (sessions/memory:trouble))

(define (acting)
  "The id of the session whose work this is, or #f: what is said to the user meanwhile is about it."
  (sessions/memory:acting))
(define (acting-for s thunk)
  "Calls THUNK as work of the session S, which a task or a thread of its own needs to be told."
  (parameterize ([sessions/memory:acting (id s)]) (thunk)))

(define (kept? s)
  "Whether S stays in memory though it is at rest, as one that somebody watches does. Plugins advise it."
  #f)

(define (create! id about)
  "Makes the session ID, unless it is there. ABOUT has its folder, and may have a title, a parent and tools."
  (%check-id! id)
  (sessions/memory:save! (cons id "chai:created") (lambda (state-of) (list (list id "created" "chai:created" about))))
  (void))

(define message
  (case-lambda
    [(id key from text call) (message id key from text call '())]
    [(id key from text call fields)
     "The record of a message, to be saved with others. CALL is the call whose news it is, a command's or an agent's, or
#f. FIELDS are what else the record holds, such as the outcome of what ended."
     (list id "message" key `(("from" . ,from) ("text" . ,text) ,@(%optional "call" call) ,@fields))]))

(define (expansion folder text)
  "What the model is shown in place of TEXT, a message of the user's to a session that works in FOLDER, or #f for TEXT
itself. It is asked once, when the message is sent. Plugins advise it."
  #f)

(define (%expansion id text)
  (let ([made (sessions/database:keyed-record id "chai:created")])
    (and made (expansion (state:ref (vector-ref made 4) "folder") text))))

(define send!
  (case-lambda
    [(id key from text) (send! id key from text #f)]
    [(id key from text call) (send! id key from text call '() #f)]
    [(id key from text call images after?)
     "Puts a message into the inbox of the session ID, once, however often it is sent with the same KEY. A plugin's keys
begin with its name, as those of clients begin with client:. IMAGES are alists with type, a media type, and data, their
bytes. A session at work takes it into the turn that goes on, or with AFTER? as a turn of its own once that has ended."
     (let ([fields `(,@(%kept-pictures images) ,@(if after? '(("after" . #t)) '())
                     ,@(%optional "expanded" (and (string=? from "user") (%expansion id text))))])
       (sessions/memory:save! (cons id key)
         (lambda (state-of) (list (message id key from text call fields)))))]))

;;; What waits

(define (waiting s)
  "The messages in the inbox of S, oldest first: alists with n, key, from, text, images, after, whether it is for after
the turn that goes on, and held, whether it waits until it is sent on."
  (let ([now (state s)])
    (map (lambda (m)
           (let ([body (state:message-body m)])
             `(("n" . ,(state:message-n m)) ("key" . ,(state:message-key m)) ("from" . ,(state:ref body "from"))
               ("text" . ,(state:ref body "text")) ("images" . ,(state:ref body "images" '#()))
               ("after" . ,(state:ref body "after" #f))
               ("held" . ,(and (or (state:state-held? now) (memv (state:message-n m) (state:state-kept now))) #t)))))
      (state:state-inbox now))))

(define (take-back! id key message-key)
  "Takes out of the inbox of the session ID the message that was sent with MESSAGE-KEY, and gives the body of its record,
or #f when a turn has it already."
  (define (of body) (find (lambda (m) (equal? (state:message-key m) message-key)) body))
  (sessions/memory:save! (cons id key)
    (lambda (state-of)
      (let ([r (sessions/database:writer-keyed-record id message-key)])
        (unless (and r (string=? (vector-ref r 1) "message")) (errorf #f "there is no such message"))
        (if (of (state:state-inbox (state-of id)))
            (list (list id "taken-back" key `(("message" . ,(vector-ref r 0)))))
            '()))))
  (and (sessions/database:keyed-record id key)
       (vector-ref (sessions/database:keyed-record id message-key) 4)))

(define (send-on! id key message-key)
  "Sends on what waits in the session ID since a stop: the message with MESSAGE-KEY, or all when that is #f."
  (sessions/memory:save! (cons id key)
    (lambda (state-of)
      (let* ([now (state-of id)]
             [waiting (filter (lambda (m) (member (state:ref (state:message-body m) "from") '("user" "the parent")))
                        (state:state-inbox now))]
             [chosen (if message-key
                         (filter (lambda (m) (equal? (state:message-key m) message-key)) waiting)
                         waiting)])
        (when (and message-key (null? chosen)) (errorf #f "no such message waits"))
        (if (or (null? chosen) (not (or (state:state-held? now) (pair? (state:state-kept now)))))
            '()
            (list (list id "sent-on" key `(("messages" . ,(list->vector (map state:message-n chosen))))))))))
  (void))

(define (name! id key title)
  "Gives the session ID the name TITLE, in the place of the one it was made with."
  (sessions/memory:save! (cons id key) (lambda (state-of) (list (list id "setting" key `(("title" . ,title))))))
  (void))

(define (stop! id key turn)
  "Ends the turn TURN of the session ID, named by the number of the request that began it, or #f for what goes on
between two turns; when TURN is 'any, whichever there is. Gives whether it did. After it only the user or its parent
begins another."
  (or (pair? (sessions/memory:save! (cons id key)
               (lambda (state-of)
                 (if (or (eq? turn 'any) (eqv? turn (state:state-turn (state-of id))))
                     (list (list id "stop" key '()))
                     '()))))
      ;; It did the first time.
      (and (sessions/database:keyed-record id key) #t)))

;;; The tree

(define (tree id)
  "Pairs of the number of each record that has a place in the conversation of the session ID and that of the one before
it, oldest first."
  (reverse (state:tree (records id 0))))

;; The records of a move to PLACE, whose summary, if there is one, is SUMMARY and SPENT.
(define (%moved id key now from place summary spent more)
  (cons (list id "moved" key
          `(("to" . ,place) ("from" . ,from) ,@(%optional "told" (state:move-text now place))
            ,@(if summary `(("summary" . ,summary) ,@spent) '())))
    (if (state:state-waits? now) more '())))

(define move!
  (case-lambda
    [(s key from to) (move! s key from to #f #f)]
    [(s key from to summarise? instructions)
     "Goes back, or to another branch, from the record FROM, at which the conversation has to end still, to that with the
number TO, and gives the number of the place. Before a message when TO is one. With SUMMARISE? what is left is
summarised first, as INSTRUCTIONS say if they are not #f, and the move happens when that is done: see moving."
     (let ([place #f] [more (ending-records s "the user went back to an earlier point" #f)])
       (sessions/memory:save! (cons (id s) key)
         (lambda (state-of)
           (let ([now (state-of (id s))])
             (set! place (state:place-of now to))
             (cond
               [(not (eqv? from (state:end-of now))) (errorf #f "the conversation has gone on since record ~a" from)]
               [(not (eq? (car (state:next-step now)) 'rest)) (errorf #f "the session is at work")]
               [(eqv? place from) '()]
               [summarise?
                (list (list (id s) "move-asked" key
                        `(("to" . ,place) ("from" . ,from) ,@(%optional "instructions" instructions))))]
               [else (%moved (id s) key now from place #f '() more)]))))
       ;; Nothing was worked out when it was done before, and what it gave then is in its record.
       (or place (state:ref (vector-ref (sessions/database:keyed-record (id s) key) 4) "to")))]))

(define (moving s)
  "The move of S that waits for the summary of what it leaves, as an alist with to and instructions, or #f."
  (let ([m (state:state-moving (state s))])
    (and m `(("to" . ,(cadr m)) ("instructions" . ,(cadddr m))))))

(define (items-left s)
  "Of what the model is shown, what the move that S waits for leaves behind. It reads the whole session."
  (state:left-items (state s) (records (id s) 0)))

(define (save-move! s text spent)
  "Moves, as S was asked to, with TEXT as the summary of what is left, or #f when nothing is to be said of it. SPENT is
what is known of the reply that wrote it, as models:answer gives it."
  (let ([more (ending-records s "the user went back to an earlier point" #f)])
    (sessions/memory:save-patiently! #f
      (lambda (state-of)
        (let* ([now (state-of (id s))] [m (state:state-moving now)])
          (if m
              (%moved (id s) #f now (state:end-of now) (cadr m) text spent more)
              '()))))))

(define (fail-move! s why)
  "Leaves S where it is, and records that the move it waits for did not happen, and WHY."
  (sessions/memory:save-patiently! #f
    (lambda (state-of)
      (let ([m (state:state-moving (state-of (id s)))])
        (if m (list (list (id s) "move-failed" #f `(("to" . ,(cadr m)) ("why" . ,why)))) '())))))

(define (label! id key n text)
  "Gives the record N of the session ID the label TEXT, or none when it is #f."
  (sessions/memory:save! (cons id key)
    (lambda (state-of)
      (unless (and (fixnum? n) (<= 1 n (state:state-n (state-of id)))) (errorf #f "there is no record ~a" n))
      (list (list id "label" key `(("on" . ,n) ,@(%optional "text" text))))))
  (void))

(define (fork! id n new)
  "Makes the session NEW, unless it is there, a copy of the session ID whose conversation is that up to its record N."
  (%check-id! new)
  (sessions/memory:save! (cons new "chai:created")
    (lambda (state-of)
      (let ([now (state-of id)])
        (map (lambda (r) (cons new r))
             (state:fork-records now id (sessions/database:writer-records id 0) (state:place-of now n))))))
  (void))

;;; Choosing a model

(define (choose! id key model effort)
  "Has the session ID use MODEL and EFFORT from its next request on. #f leaves a choice as it is, \"\" takes it back."
  (sessions/memory:save! (cons id key)
    (lambda (state-of)
      (list (list id "setting" key `(,@(%optional "model" model) ,@(%optional "effort" effort))))))
  (void))

;;; Making room

(define (want-room! id key words)
  "Asks for room in the session ID, as soon as nothing goes on. WORDS say what the summary is to keep."
  (sessions/memory:save! (cons id key) (lambda (state-of) (list (list id "room-wanted" key `(("words" . ,words))))))
  (void))

(define (drop-room! s)
  "Gives up making room, when none could be made."
  (sessions/memory:save-patiently! #f
    (lambda (state-of)
      (let ([now (state-of (id s))])
        (if (or (state:wanted now) (state:state-long? now)) (list (list (id s) "room-wanted" #f '())) '())))))

(define (make-room! s)
  "Summarises: makes the conversation of S shorter with save-summary!, or gives up with drop-room!; and when S is moving,
summarises what it leaves, with save-move!, or gives up with fail-move!. What makes summaries overrides this."
  (cond
    [(moving s) (fail-move! s "no plugin summarises")]
    [else
     (report-warning 'sessions "no plugin makes room in ~a" (id s))
     (drop-room! s)]))

(define (save-summary! s text from spent)
  "From now on the model is shown TEXT in place of what comes before the item with the number FROM, or of all when it is
#f. SPENT is what is known of the reply that wrote it, as models:answer gives it, with tokens at least."
  (sessions/memory:save-patiently! #f
    (lambda (state-of)
      (list (list (id s) "summary" #f `(("text" . ,text) ,@(%optional "from" from) ,@spent))))))

;;; A plugin's own records

(define (note! id key plugin data)
  "Saves a record of the plugin PLUGIN, a symbol, with DATA, any JSON value, at the end of the conversation of the session
ID. A Chai without that plugin keeps it and passes over it."
  (sessions/memory:save! (and key (cons id key))
    (lambda (state-of) (list (list id "note" key `(("plugin" . ,(symbol->string plugin)) ("data" . ,data))))))
  (void))

;;; Pictures, which records name by their content

(define %pictures (string-append folder "/pictures"))

(define (picture-path file) "Where the picture that a record names FILE is." (string-append %pictures "/" file))

;; Puts BYTES into a file of FOLDER named by them, with the ending ENDING, and gives its name.
(define (%keep! folder ending bytes)
  (let* ([file (format "~(~64,'0x~).~a" (bytevector-uint-ref (digest sha256 bytes) 0 'big 32) ending)]
         [path (string-append folder "/" file)])
    (unless (file-exists? path)
      (make-folders! folder)
      ;; Two calls can keep the same content at one time.
      (let ([new (format "~a.~a.~a" path (get-process-id) (get-thread-id))])
        (call-with-port (open-file-output-port new (file-options no-fail)) (lambda (out) (put-bytevector out bytes)))
        (sync! new)
        (rename-file new path)
        (sync! folder)))
    file))

;; IMAGE has type, a media type, and data, its bytes. Gives what a record holds of it.
(define (%keep-picture! image)
  (let ([type (cdr (assoc "type" image))])
    `(("type" . ,type)
      ("file" . ,(%keep! %pictures
                   (cond
                     [(member type '("image/png" "image/gif" "image/webp")) (substring type 6 (string-length type))]
                     [(string=? type "image/jpeg") "jpg"]
                     [else "picture"])
                   (cdr (assoc "data" image)))))))

(define (%kept-pictures images)
  (if (null? images) '() `(("images" . ,(list->vector (map %keep-picture! images))))))

;; What a Chai that ended in the middle of keeping left.
(define (%remove-unkept! folder)
  (when (file-directory? folder)
    (for-each
      (lambda (name)
        ;; A kept file has one ending alone.
        (unless (string=? (path-extension (path-root name)) "")
          (delete-file (string-append folder "/" name))))
      (directory-list folder))))

(define %told (string-append folder "/told"))

(define (keep-told! s system tools)
  "Records, when it is not what was recorded last, what the model of S is told beside the conversation: SYSTEM, the
texts of the system prompt, and TOOLS, as a request has them."
  (let ([body `(("system" . ,(list->vector
                               (map (lambda (text) (%keep! %told "txt" (string->utf8 text))) system)))
                ("tools" . ,(%keep! %told "json" (json->bytevector tools))))])
    (unless (equal? body (state:state-told (state s)))
      (sessions/memory:save-patiently! #f (lambda (state-of) (list (list (id s) "told" #f body)))))))

;;; Asking the user

(define ask!
  (case-lambda
    [(s call key text) (ask! s call key text '() (lambda (n) (void)))]
    [(s call key text choices told)
     "Asks the user TEXT for the call CALL, and gives his answer, however long that takes. CHOICES are answers he may
pick from; he may write his own all the same. With the same KEY it is the same question, so a call that begins again
after a restart does not ask twice. TOLD is called with the number of the question's record while it waits."
     (let ([asked (lambda ()
                    (find (lambda (q) (string=? (state:question-key q) key)) (state:state-questions (state s))))])
       (sessions/memory:save-patiently! (cons (id s) key)
         (lambda (state-of)
           (list (list (id s) "question" key
                   `(("call" . ,call) ("text" . ,text)
                     ,@(if (null? choices) '() `(("choices" . ,(list->vector choices)))))))))
       (let ([q (asked)]) (when (and q (not (state:question-answer q))) (told (state:question-n q))))
       (wait-until s (lambda () (let ([q (asked)]) (or (not q) (state:question-answer q)))))
       (let ([q (asked)]) (if q (state:question-answer q) (errorf #f "the call has ended"))))]))

(define (answer! id n text)
  "Answers the question that is the record N of the session ID. The first answer counts."
  (sessions/memory:save! #f (lambda (state-of) (list (list id "answer" #f `(("question" . ,n) ("text" . ,text))))))
  (void))

;;; What a loop saves

(define (save-asked! s)
  "Takes all of the inbox for a request to the model, which is to be shown the session's history then. Gives the
request's number, or #f when the session is to stop."
  (let ([numbers (sessions/memory:save-patiently! #f
                   (lambda (state-of)
                     (let ([now (state-of (id s))])
                       (if (state:state-stopping? now)
                           '()
                           (list (list (id s) "asked" #f
                                   `(("takes" . ,(list->vector (map state:message-n (state:to-take now))))
                                     ("turn" . ,(or (state:state-turn now) (+ 1 (state:state-n now)))))))))))])
    (and (pair? numbers) (car numbers))))

(define (save-reply! s asked reply)
  "Saves the reply to the request ASKED. REPLY is an alist with what a reply record holds: parts, stop, vendor and model
at least."
  (sessions/memory:save-patiently! #f
    (lambda (state-of) (list (list (id s) "reply" #f (cons (cons "asked" asked) reply))))))

(define (save-try! s asked try)
  "Records a try of a request that is given up for another: TRY has why, kind and what a reply record holds of its reply.
ASKED is the request's number, or #f for one that answers the user nothing, such as for a summary."
  (sessions/memory:save-patiently! #f
    (lambda (state-of) (list (list (id s) "tried" #f (if asked (cons (cons "asked" asked) try) try))))))

(define (save-failure! s asked failure)
  "Saves that the request ASKED had no reply. FAILURE is an alist with why and kind, and maybe too-long, retry-at and what
a reply record holds of the reply that broke off."
  (sessions/memory:save-patiently! #f
    (lambda (state-of)
      (if (eqv? asked (state:state-asked (state-of (id s))))
          (list (list (id s) "failed" #f (cons (cons "asked" asked) failure)))
          '()))))

(define (save-start! s call)
  (sessions/memory:save-patiently! #f (lambda (state-of) (list (list (id s) "started" #f `(("call" . ,call)))))))

(define (%shortened text) (if (> (string-length text) 200) (string-append (substring text 0 200) " ...") text))

;; A call that goes on in the background has its result already, so its end comes as a message; one that a stop ended
;; has no use for either.
(define (save-outcome! s call outcome text images data)
  "Saves the outcome of the call CALL of S. IMAGES are alists with type and data, the bytes; DATA is what a tool gives
beside its TEXT, any JSON value, or #f."
  (define pictures (%kept-pictures images))
  (sessions/memory:save-patiently! #f
    (lambda (state-of)
      (let* ([now (state-of (id s))] [found (state:find-call now call)])
        (cond
          [(not found) '()]
          [(not (state:call-ended? found))
           (list (list (id s) "ended" #f
                   `(("call" . ,call) ("outcome" . ,outcome) ("text" . ,text) ,@pictures ,@(%optional "data" data))))]
          [(exists (lambda (c) (string=? (state:call-id c) call)) (state:state-background now))
           (let ([about (format "the background call ~a (~a ~a)" call (state:call-name found)
                          (%shortened (json->string (state:call-arguments found))))])
             (list (message (id s) (string-append "chai:end of " call) about text call
                     `(("outcome" . ,outcome) ,@pictures ,@(%optional "data" data)))))]
          [else '()])))))

(define (waits? s)
  "Whether S, whose turn ends, has something under way whose news will begin another. Plugins advise it."
  (pair? (background s)))

(define (ending-records s why waits?)
  "Records to save together with the end of a turn of S, which ends for the reason WHY. Plugins advise it."
  '())

(define (end-turn! s why)
  "Ends the turn. A call that is still open gets a result that says what is known of it."
  (let* ([waits? (and (string=? why "done") (waits? s) #t)] [more (ending-records s why waits?)])
    (sessions/memory:save-patiently! #f
      (lambda (state-of)
        (let ([now (state-of (id s))])
          ;; A stop that came meanwhile has its own end, of which others are told.
          (if (and (state:state-stopping? now) (string=? why "done"))
              '()
              (append (map (lambda (r) (cons (id s) r)) (state:ending-records now why waits?)) more)))))))

;; An end that somebody asked for, however often, says nothing against what was under way.
(define %orderly (string-append folder "/ended-orderly"))

;; Each in a task of its own: on a full disk its note has to wait, and Chai is to listen meanwhile.
(define (%go-on id orderly?)
  (guard (c [(not (cancelled? c)) (report c)])
    (sessions/memory:save-patiently! #f
      (lambda (state-of)
        (let ([m (state:state-moving (state-of id))])
          (if m
              (list (list id "move-failed" #f
                      `(("to" . ,(cadr m)) ("why" . "Chai ended while the summary of the branch left was made"))))
              '()))))
    (unless orderly?
      (sessions/memory:save-patiently! #f
        (lambda (state-of)
          (let ([s (state-of id)])
            (if (or (eq? (car (state:next-step s)) 'rest) (state:asks-only? s))
                '()
                (list (list id "restarted" #f '())))))))
    (open id)))

(sessions/memory:start! drive opened changed)
(timers:run-after 1 (lambda () (sessions/memory:forget-idle! (seconds-kept) kept?)) 1)
;; The log writes what a condition holds as it is.
(advice-add! report (lambda (next c) (next (without-header-values c))))
;; What was under way when Chai ended goes on once every plugin is there.
(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (let ([orderly? (file-exists? %orderly)])
      (delete-file %orderly)
      (for-each (lambda (id) (spawn-task (lambda (restore) (%go-on id orderly?)))) (sessions/database:busy)))))
(on-exit (lambda () (close-port (open-file-output-port %orderly (file-options no-fail)))))
(%remove-unkept! %pictures)
(%remove-unkept! %told)
