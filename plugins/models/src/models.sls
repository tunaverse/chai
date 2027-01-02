#!chai
(plugin models)
(import (chai) (sessions) (sessions conditions) (tools) (options) (tables) (timers) (plugins) (ai)
        (only (ai conversation) failure-retry-after) (only (ai image) base64) (prefix (sessions state) state:))

(tables:define-table providers
  "Maps a vendor's name to a procedure of no arguments that gives its chez-ai provider. A model is named PROVIDER/ID.")

(tables:define-table sign-ins
  "Maps a vendor's name to how its accounts are signed in to and out of, made with models:make-sign-in.")

(define-record-type (%sign-in make-sign-in sign-in?)
  (sealed #t)
  (fields (immutable label sign-in-label) (immutable usage sign-in-usage) (immutable accounts sign-in-accounts)
          (immutable in sign-in-procedure) (immutable out sign-out-procedure))
  (protocol
    (lambda (new)
      (lambda (label usage accounts sign-in sign-out)
        "How a vendor is signed in to. LABEL is its name for the user, and USAGE the address of its page about an account, or
#f. The procedures run on threads of their own. (ACCOUNTS) gives the accounts there are, each an alist with name,
signed-in (#t or #f) and maybe as, who is signed in, such as an email address.

(SIGN-IN NAME SHOW PASTED REFUSE KEEP) signs in to the account NAME and returns who that is, or #f. (SHOW PAGE) tells the
user what to do: PAGE is an alist with address, the page for his browser, and maybe code, to type there; paste, what he
may bring back, such as \"Address\"; and note, said with it. (PASTED) waits a moment and gives what he pasted, or #f;
call it over and over while waiting, as it raises when the sign-in is to end, whereupon close what was opened. (REFUSE
WHY) tells why what was pasted was not taken. Save the account in a thunk given to (KEEP THUNK), which raises instead
of calling it when the sign-in is to end.

(SIGN-OUT NAME) signs out of the account and returns #t, or, when the vendor did not confirm that the sign-in has ended,
a text that says where the user can end it himself.

What these raise is shown to the user and saved, so it must quote no token, code or pasted text."
        (assert (string? label))
        (assert (or (not usage) (string? usage)))
        (assert (and (procedure? accounts) (procedure? sign-in) (procedure? sign-out)))
        (new label usage accounts sign-in sign-out)))))

(define (raise-signed-out vendor account why)
  "Raises from a provider that VENDOR's account ACCOUNT is to be signed in to first, WHY saying so to the user. The
record of the failed request names both, so that a client can offer the sign-in."
  (raise (condition (make-signed-out vendor account) (make-message-condition why))))

(define (%level? v) (and (member v '("none" "minimal" "low" "medium" "high" "xhigh" "max")) #t))

(options:define-option model #f (lambda (v) (or (not v) (string? v)))
  "The model that sessions use, such as \"anthropic/claude-sonnet-5-5\", unless the user chooses another for one.")
(options:define-option effort #f (lambda (v) (or (not v) (%level? v)))
  "How hard the model is to think: none, minimal, low, medium, high, xhigh or max. #f leaves it to the vendor.")
(options:define-option seconds-without-network 600 (lambda (v) (and (real? v) (>= v 0)))
  "How long a request is tried again while the network is away.")
(options:define-option window 200000 (lambda (v) (and (fixnum? v) (> v 0)))
  "How many tokens a request and its reply can have together, for a model that is not known.")

;;; Providers that take a key

(define (key? v)
  "Whether V says where a key comes from: (variable NAME), (file PATH) or (command LINE)."
  (and (list? v) (= (length v) 2) (memq (car v) '(variable file command)) (string? (cadr v))))

(define (%credential key)
  (define (expanded path)
    (if (and (> (string-length path) 1) (string=? (substring path 0 2) "~/"))
        (string-append (or (getenv "HOME") "") (substring path 1 (string-length path)))
        path))
  (case (car key)
    [(variable) (key-from-variable (cadr key))]
    [(file) (key-from-file (expanded (cadr key)))]
    [else (key-from-command (cadr key))]))

(define (add-key-provider! name make key url)
  "Adds the vendor NAME, whose provider MAKE makes from a credential. KEY and URL give where its key comes from and another
address for it, or #f."
  ;; A provider is kept, as a key from a command is asked for once.
  (define made (make-hashtable equal-hash equal?))
  (tables:set! providers name
    (lambda ()
      (let ([chosen (cons (key) (url))])
        (or (hashtable-ref made chosen #f)
            (let* ([provider (make (%credential (car chosen)))]
                   [provider (if (cdr chosen) (at-url provider (cdr chosen)) provider)])
              (hashtable-set! made chosen provider)
              provider))))))

;;; Models

(define (%split name)
  (let loop ([i 0])
    (cond
      [(= i (string-length name)) (errorf #f "a model is named PROVIDER/ID, not ~s" name)]
      [(char=? (string-ref name i) #\/) (values (substring name 0 i) (substring name (+ i 1) (string-length name)))]
      [else (loop (+ i 1))])))

(define (%provider name)
  ((or (tables:ref providers name) (errorf #f "no plugin gives the vendor ~a" name))))

;; The provider and the model's id of the name a session has.
(define (%chosen name)
  (unless name (errorf #f "no model is set; set the option models:model, such as \"anthropic/claude-sonnet-5-5\""))
  (let-values ([(vendor id) (%split name)])
    (values (%provider vendor) id)))

(define (name-of s) "The model that the session S uses, as PROVIDER/ID, or #f." (or (sessions:model s) (model)))
(define (effort-of s) "How hard the model of the session S is to think, or #f." (or (sessions:effort s) (effort)))

(define (window-of s)
  "How many tokens a request and its reply can have together in the session S."
  (let ([name (name-of s)])
    (or (and name
             (let-values ([(provider id) (%chosen name)])
               (let ([found (find-model provider id)]) (and found (model-window found)))))
        (window))))

(define (takes-pictures s)
  "Whether the model of the session S is shown pictures; 'null when that is not known. One that takes none is told that
there was one."
  (let ([found (and (name-of s)
                    (guard (c [(not (cancelled? c)) #f])
                      (let-values ([(provider id) (%chosen (name-of s))]) (find-model provider id))))])
    (if found (and (memq 'image (model-inputs found)) #t) 'null)))

(define (check-choice name level)
  "Raises unless NAME, or \"\", can be a session's model and LEVEL, or \"\", its effort."
  (when (and name (not (string=? name ""))) (let-values ([(provider id) (%chosen name)]) (void)))
  (when (and level (not (string=? level "")) (not (%level? level))) (errorf #f "there is no effort ~s" level)))

;; A request to a vendor whose key is to come from a variable that is not set, or which is signed in to and has no account
;; that is, can only fail. Whether a file or a command gives a key is not looked at, as the user set those himself and is
;; to be told what is wrong with them.
(define (%askable? name provider)
  (let ([variable (provider-key-variable provider)] [sign-in (tables:ref sign-ins name #f)])
    (and (or (not variable) (and (getenv variable) #t))
         (or (not sign-in)
             (exists (lambda (account) (cdr (assoc "signed-in" account))) ((sign-in-accounts sign-in)))))))

(define (catalog)
  "The models that are known of the vendors that can be asked: alists with model, window, max-output, efforts and
prices. One whose key is to come from an environment variable that is not set cannot, nor one without an account that is
signed in."
  (define (number x) (or x 'null))
  (apply append
    (map (lambda (entry)
           (guard (c [(not (cancelled? c)) (report c) '()])
             (map (lambda (m)
                    (let ([prices (model-prices m)])
                      `(("model" . ,(string-append (car entry) "/" (model-id m)))
                        ("window" . ,(number (model-window m))) ("max-output" . ,(number (model-max-output m)))
                        ("images" . ,(and (memq 'image (model-inputs m)) #t))
                        ("efforts" . ,(list->vector (map symbol->string (model-efforts m))))
                        ("prices" . ,(if prices
                                         `(("input" . ,(number (prices-input prices)))
                                           ("output" . ,(number (prices-output prices)))
                                           ("cache-read" . ,(number (prices-cache-read prices)))
                                           ("cache-write" . ,(number (prices-cache-write prices))))
                                         'null)))))
               (let ([provider ((cdr entry))]) (if (%askable? (car entry) provider) (provider-models provider) '())))))
      (tables:entries providers))))

(define (choices)
  "The names a session can be given: PROVIDER/ID for each model that a vendor that can be asked lists, and PROVIDER/ for
one that lists none."
  (apply append
    (map (lambda (entry)
           (guard (c [(not (cancelled? c)) (report c) '()])
             (let* ([provider ((cdr entry))] [listed (provider-models provider)])
               (map (lambda (id) (string-append (car entry) "/" id))
                 (cond
                   [(not (%askable? (car entry) provider)) '()]
                   [(null? listed) '("")]
                   [else (map model-id listed)])))))
      (tables:entries providers))))

(define (known? name)
  "Whether NAME is PROVIDER/ID of a model that the vendor lists, or of a vendor that lists none, and can be asked."
  (guard (c [(not (cancelled? c)) #f])
    (let-values ([(provider id) (%chosen name)] [(vendor id-again) (%split name)])
      (and (%askable? vendor provider) (or (null? (provider-models provider)) (and (find-model provider id) #t))))))

;;; What a request holds

;; The documentation is in this plugin's folder, since a plugin is fetched as its folder alone and the program's
;; repository may not be on the user's computer. The folder is found while the plugin loads, on the main thread, whose
;; library folders are up to date.
(define %documentation (string-append (path-parent (path-parent (module-file '(models)))) "/docs"))

(define (%about-chai)
  (format "You run in Chai, an agent program. Its documentation is in ~a: plugins.md (writing a plugin or a skill, and \
           the options of Chai's plugins), protocol.md (what a client of Chai sends and gets), records.md (how sessions \
           are saved and where Chai keeps its files), chatgpt.md (signing in to a ChatGPT plan). The user configures \
           Chai in ~a. Read the documentation when you are asked about Chai, or for a plugin of it."
    %documentation (plugins:configuration-file)))

(define (system s)
  "The parts of the system prompt of the session S. Plugins advise it to add their own."
  (list
    "You are an agent that works for a user on their computer, with the tools you are given. Do what is asked and nothing \
     more. Say plainly what you did and what did not work."
    (%about-chai)
    (let ([today (current-date)])
      (format "The session's folder is ~a, and relative paths start there. Today is ~4,'0d-~2,'0d-~2,'0d. The system is ~a."
        (sessions:about s "folder") (date-year today) (date-month today) (date-day today)
        (if (memq (machine-type) '(a6osx ta6osx arm64osx tarm64osx)) "macOS" "Linux")))))

;; The call N of a reply, which Chai names by the number of the reply and N, has the vendor's own name in the reply.
(define (%call-number id)
  (let loop ([i (- (string-length id) 1)])
    (if (char=? (string-ref id i) #\.) (string->number (substring id (+ i 1) (string-length id))) (loop (- i 1)))))

(define (%messages items)
  (define (text text) `(("type" . "text") ("text" . ,text)))
  (define (picture image)
    (let ([bytes (call-with-port (open-file-input-port (sessions:picture-path (state:ref image "file"))) get-bytevector-all)])
      `(("type" . "image") ("media-type" . ,(state:ref image "type")) ("data" . ,(base64 bytes)))))
  (let loop ([items items] [calls '()] [made '()])
    (if (null? items)
        (reverse made)
        (let* ([item (cdar items)] [role (state:ref item "role")])
          (cond
            [(string=? role "user")
             (let ([images (state:ref item "images")])
               (loop (cdr items) calls
                 (cons (if images
                           (json->message
                             `(("role" . "user")
                               ("parts" . ,(list->vector
                                             (cons (text (state:ref item "text")) (map picture (vector->list images)))))))
                           (user-message (state:ref item "text")))
                   made)))]
            [(string=? role "assistant")
             (let ([reply (json->message (state:ref item "message"))])
               (loop (cdr items) (filter tool-call? (reply-parts reply)) (cons reply made)))]
            [else
             (let ([call (list-ref calls (- (%call-number (state:ref item "call")) 1))])
               (loop (cdr items) calls
                 (cons (json->message
                         `(("role" . "tool") ("call-id" . ,(tool-call-id call)) ("name" . ,(state:ref item "name"))
                           ("parts" . ,(list->vector
                                         (cons (text (state:ref item "text")) (map picture (vector->list (state:ref item "images" '#()))))))
                           ("error" . ,(state:ref item "error" #f))))
                   made)))])))))

(define (%tools offered)
  (map (lambda (tool) (make-tool (state:ref tool "name") (state:ref tool "description") (state:ref tool "parameters")))
    (vector->list offered)))

;;; Asking

(define %under-way 0)
(define %finishing? #f)

(define (finish! seconds)
  "Begins no request any more, and returns when no reply comes in, after SECONDS at most."
  (set! %finishing? #t)
  (let loop ([left (* 20 seconds)])
    (when (and (> %under-way 0) (> left 0)) (timers:sleep 1/20) (loop (- left 1)))))

;; Pauses until READY? gives true or SECONDS have passed.
(define (%wait-up-to s seconds ready?)
  (define due? #f)
  (define timer (spawn-task (lambda (restore) (timers:sleep seconds) (set! due? #t) (sessions:touch! s))))
  (sessions:wait-until s (lambda () (or due? (ready?))))
  (cancel-task timer))

;; A request of the session S on a thread of its own. Gives the reply, or #f when the session was stopped before there was
;; one. A task that is ended while it waits, as by the user's freeing the main thread, cancels its request.
(define (%ask s provider id messages parts tools effort show)
  (when %finishing? (suspend (lambda (resume) (void))))
  (set! %under-way (+ %under-way 1))
  (let* ([canceller (make-canceller)]
         [options (completion-options [system parts] [tools tools] [effort effort] [session (sessions:id s)]
                    [on-event (lambda (event) (when (text-delta? event) (show (delta-text event))))]
                    [canceller canceller])]
         [asking (fork-task (lambda (restore) (hold-raise (lambda () (complete provider id messages options)))))])
    (define (done?) (eq? (task-state asking) 'done))
    (define (give-up!)
      (unless (done?)
        (cancel! canceller)
        (spawn-task (lambda (restore) (timers:sleep 3) (stop-task asking)))))
    (spawn-task (lambda (restore) (join-task asking) (set! %under-way (- %under-way 1)) (sessions:touch! s)))
    ;; Not a dynamic-wind, whose after thunk would run at every pause.
    (guard (c [(cancelled? c) (give-up!) (raise c)])
      (sessions:wait-until s (lambda () (or (sessions:stopping? s) (done?))))
      (unless (done?)
        (give-up!)
        ;; A vendor of a plugin's own may not heed the canceller, and need not stop when it is ended.
        (%wait-up-to s 3 done?))
      (and (done?)
           (let-values ([(how detail) (join-task asking)])
             (and (eq? how 'returned) (held-value (car detail))))))))

;; Waits MS before a request is tried again, unless the session is stopped. Gives whether to go on.
(define (%wait s ms)
  (%wait-up-to s (/ ms 1000) (lambda () (sessions:stopping? s)))
  (not (sessions:stopping? s)))

;; How long to wait before the next try of a request that found no network, after TRIES of them, begun at SINCE, or #f
;; when it has been long enough. A network can be away for minutes, as when the computer has just woken.
(define (%network-delay failure tries since)
  (and (eq? (failure-kind failure) 'network)
       (< (- (%seconds-now) since) (seconds-without-network))
       (* 1000 (min 30 (expt 2 (min 5 (- tries 1)))))))
(define (%seconds-now) (time-second (current-time 'time-monotonic)))

;; The last reply of as many tries as are worth it, or #f when the session was stopped, and what a record holds of it.
;; Each try given up for another is recorded, ASKED being the request's number or #f. ANEW is called before each try but
;; the first.
(define (%request s asked messages parts tools show anew)
  (let-values ([(provider id) (%chosen (name-of s))])
    (let* ([level (let ([level (effort-of s)]) (and level (string->symbol level)))]
           [since (%seconds-now)])
      (let try ([messages messages] [tries 1] [stripped? #f])
        (let* ([reply (%ask s provider id messages parts tools level show)]
               [failure (and reply (reply-failure reply))])
          (define (record) (%record-of reply provider id level))
          (define (given-up!) (sessions:save-try! s asked (%failure reply (record))))
          (cond
            ;; A vendor that refuses the reasoning it signed itself is asked without it.
            [(and failure (eq? (failure-kind failure) 'vendor-data) (not stripped?))
             (given-up!)
             (anew)
             (try (without-reasoning messages) tries #t)]
            [(and failure (or (retry-delay reply tries) (%network-delay failure tries since)))
             => (lambda (ms)
                  (given-up!)
                  (cond
                    ;; Said once when it goes on for longer than a moment.
                    [(and (eq? (failure-kind failure) 'network) (> tries 3))
                     (when (= tries 4)
                       (report-warning 'models "~a: the network is away; trying again for up to ~a minutes: ~a"
                         (sessions:id s) (round (/ (seconds-without-network) 60)) (failure-message failure)))]
                    [else
                     (report-warning 'models "~a: ~a; trying again in ~a seconds" (sessions:id s)
                       (failure-message failure) (exact (round (/ ms 1000))))])
                  (if (%wait s ms)
                      (begin (anew) (try messages (+ tries 1) stripped?))
                      (values #f '())))]
            [reply (values reply (record))]
            [else (values #f '())]))))))

(define (%tokens reply)
  (let ([usage (reply-usage reply)])
    (if usage
        (+ (or (usage-uncached usage) 0) (or (usage-cache-read usage) 0) (or (usage-cache-write usage) 0)
           (or (usage-output usage) 0))
        0)))

;; Dollars for a million tokens of each kind, as they are for a request of this size.
(define (%price reply provider id)
  (let* ([model (or (find-model provider (reply-model reply)) (find-model provider id))]
         [prices (and model (model-prices model))]
         [usage (reply-usage reply)])
    (if (not prices)
        '()
        (let* ([input (if usage
                          (+ (or (usage-uncached usage) 0) (or (usage-cache-read usage) 0) (or (usage-cache-write usage) 0))
                          0)]
               [prices (fold-left (lambda (prices tier) (if (> input (car tier)) (cdr tier) prices)) prices
                         (prices-tiers prices))])
          `(("price" . ,(remp (lambda (entry) (not (cdr entry)))
                          `(("input" . ,(prices-input prices)) ("output" . ,(prices-output prices))
                            ("cache-read" . ,(prices-cache-read prices))
                            ("cache-write" . ,(prices-cache-write prices))))))))))

;; A reply as a record holds it: its vendor's parts in the order they came, what it took, and what that cost then.
(define (%record-of reply provider id effort)
  (append (remp (lambda (field) (string=? (car field) "role")) (message->json reply))
    `(("tokens" . ,(%tokens reply)) ,@(if effort `(("effort" . ,(symbol->string effort))) '())
      ,@(%price reply provider id))))

(define (%time ms-from-now)
  (let ([date (time-utc->date (add-duration (current-time 'time-utc) (make-time 'time-duration 0 (div ms-from-now 1000))))])
    (format "~2,'0d:~2,'0d" (date-hour date) (date-minute date))))

(define (%failure reply record)
  (let* ([failure (reply-failure reply)] [kind (failure-kind failure)] [after (failure-retry-after failure)])
    `(("why" . ,(format "~a: ~a~a" kind (failure-message failure)
                  (if after (format " (it can be asked again at ~a)" (%time after)) "")))
      ("kind" . ,(symbol->string kind))
      ,@(if (memq kind '(too-long too-big)) '(("too-long" . #t)) '())
      ,@(if after
            `(("retry-at" . ,(+ after (let ([now (current-time 'time-utc)])
                                        (+ (* 1000 (time-second now)) (div (time-nanosecond now) 1000000))))))
            '())
      ,@record)))

(define %stopped '(("why" . "stopped") ("kind" . "stopped")))

;; What the user saw of a reply that never came to be one.
(define (%seen s)
  (let-values ([(asked pieces at text) (sessions:live s #f 0)])
    (if (string=? text "") '() `(("parts" . ,(vector `(("type" . "text") ("text" . ,text))))))))

(define (reply! s tools)
  "Shows the model the session S, its inbox included, and saves the reply, or why there is none. Returns early when the
session is to stop."
  (let ([asked (sessions:save-asked! s)])
    (when asked
      (guard (c [(not (cancelled? c))
                 (sessions:save-failure! s asked
                   `(("why" . ,(condition-text c)) ("kind" . "error")
                     ,@(if (signed-out? c)
                           `(("sign-in" . (("vendor" . ,(signed-out-vendor c)) ("account" . ,(signed-out-account c)))))
                           '())))])
        (let*-values ([(parts) (system s)]
                      [(offered) (%tools tools)]
                      [(told) (sessions:keep-told! s parts tools)]
                      [(reply record)
                       (%request s asked (%messages (sessions:items s)) parts offered
                         (lambda (text) (sessions:show! s asked text))
                         (lambda () (sessions:show-anew! s asked)))])
          (cond
            [(not reply)
             (when (sessions:stopping? s) (sessions:save-failure! s asked (append %stopped (%seen s))))]
            [(eq? (reply-stop reply) 'cancelled) (sessions:save-failure! s asked (append %stopped record))]
            [(reply-failure reply) (sessions:save-failure! s asked (%failure reply record))]
            [else (sessions:save-reply! s asked record)]))))))

(define (answer s instructions text)
  "The reply to TEXT alone, under INSTRUCTIONS in place of the system prompt, for the session S, whose task waits for it:
two values, its text, and what a record holds of it but the parts. Two #f when S is to stop. Raises when there is none."
  (let-values ([(reply record)
                (%request s #f (list (user-message text)) (list instructions) '() (lambda (text) (void))
                  (lambda () (void)))])
    (cond
      [(not reply) (values #f #f)]
      [(eq? (reply-stop reply) 'cancelled)
       (sessions:save-try! s #f (append %stopped record))
       (values #f #f)]
      [(reply-failure reply)
       => (lambda (failure)
            (sessions:save-try! s #f (%failure reply record))
            (errorf #f "~a" (failure-message failure)))]
      [else
       (values (reply-text reply)
         (remp (lambda (field) (member (car field) '("parts" "stop" "vendor-stop" "vendor-data" "id"))) record))])))

;; What a command finds of the environment leaves out where the vendors' keys are.
(define (%key-variables)
  (fold-left
    (lambda (found entry)
      (let ([variable (guard (c [(not (cancelled? c)) (report c) #f]) (provider-key-variable ((cdr entry))))])
        (if variable (cons variable found) found)))
    (list "ANTHROPIC_API_KEY" "OPENAI_API_KEY")
    (tables:entries providers)))

(advice-add! tools:environment
  (lambda (next)
    (let ([keys (%key-variables)])
      (remp (lambda (variable) (member (car variable) keys)) (next)))))
