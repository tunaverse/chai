;;; A command runs under a small shell of its own, in a session of its own,
;;; and leaves its output and its exit status in files, so that the engine that
;;; reads them need not be the one that started it.
(library (chai tools bash)
  (export add-bash! bash-tool most-output)
  (import (except (chezscheme) process) (host) (process) (chai plugin))

  ;; Making the claim folder is atomic, so exactly one of this shell and an
  ;; engine that finds the call unsettled gets it. The numbers are written over
  ;; what the engine put there, so that a full disk cannot lose a status.
  (define runner "
    printf '%-10s' $$ 1<> \"$1/pid\"
    mkdir \"$1/claim\" 2>/dev/null || exit 125
    folder=\"$1\"; shift
    \"$@\" < /dev/null
    printf '%-4s' $? 1<> \"$folder/status\"")

  (define (in folder name) (string-append folder "/" name))
  (define (claim folder) (in folder "claim"))
  (define (output folder) (in folder "output"))
  ;; There once the command was stopped from outside, for the thread that waits
  ;; for it: the command may not have begun yet.
  (define (cancelled folder) (in folder "cancelled"))
  ;; What else a command is stopped for, so that the next engine can say it too.
  (define (stopped folder) (in folder "stopped"))

  (define (write-text path text)
    (call-with-output-file path (lambda (out) (display text out)) 'truncate))
  (define (read-text path)
    (let ([text (call-with-input-file path get-string-all)]) (if (eof-object? text) "" text)))

  ;; Each try has a folder of its own, as the shell of an earlier one can
  ;; still be on its way to the claim there.
  (define (new-try call)
    (let ([folder (call-work-folder call)])
      (let loop ([n 1])
        (let ([try (number->string n)])
          (if (file-exists? (in folder try)) (loop (+ n 1)) try)))))
  (define (prepare! folder)
    (mkdir folder #o700)
    (write-text (in folder "pid") (make-string 10 #\space))
    (write-text (in folder "status") (make-string 4 #\space)))

  ;; The folder goes once the call has its result, which a cancel may come just
  ;; after.
  (define (number-in folder name)
    (guard (c [(i/o-file-does-not-exist-error? c) #f])
      (string->number (list->string (remv #\space (string->list (read-text (in folder name))))))))
  (define (exit-code folder) (number-in folder "status"))

  (define c-flock
    (begin
      (load-shared-object #f)
      (foreign-procedure "flock" (int int) int)))
  (define lock-exclusive-nonblocking 6)
  (define (lock! port) (fx= 0 (c-flock (port-file-descriptor port) lock-exclusive-nonblocking)))

  ;; A lock belongs to the open file, so it lasts until the last process that
  ;; has the output open has ended, whoever started it.
  (define (ended? folder)
    (guard (c [(i/o-file-does-not-exist-error? c) #t])
      (call-with-port (host-open-regular-file (output folder)) lock!)))

  (define (spawn! call folder words)
    ;; Any other way to open it would let a command that starts at this moment
    ;; inherit it, and hold its lock.
    (let ([port (host-open-new-file (output folder) #o600 (buffer-mode none))])
      (dynamic-wind
        void
        (lambda ()
          (lock! port)
          (spawn-process "/bin/sh" (cons* "-c" runner "sh" folder words)
            (process-options [new-session #t] [directory (call-folder call)]
              [environment (call-environment call)] [stdin 'null] [stdout port]
              [stderr 'stdout])))
        (lambda () (close-port port)))))

  (define (monotonic-milliseconds)
    (let ([t (current-time 'time-monotonic)])
      (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))
  (define (seconds-now) (time-second (current-time 'time-utc)))
  (define (milliseconds ms) (make-time 'time-duration (* 1000000 (mod ms 1000)) (div ms 1000)))

  (define kill-patience 1000)

  ;; While the lock is held some process of the command remains, so the
  ;; number of its group cannot have been given to another program.
  (define (stop! folder)
    (define (signal! signal)
      (let ([pid (number-in folder "pid")])
        (when (and pid (> pid 1) (not (ended? folder))) (signal-group! pid signal))))
    (define (wait-for-end)
      (let ([end (+ (monotonic-milliseconds) kill-patience)])
        (let loop ()
          (unless (or (ended? folder) (> (monotonic-milliseconds) end))
            (sleep (milliseconds 10))
            (loop)))))
    (signal! 15)
    (wait-for-end)
    (signal! 9)
    (wait-for-end))

  (define c-kill (foreign-procedure "kill" (int int) int))
  (define (signal-group! group signal) (c-kill (- group) signal))

  (define (size-of folder) (call-with-port (host-open-regular-file (output folder)) port-length))

  (define (bytes-of folder from count)
    (call-with-port (host-open-regular-file (output folder))
      (lambda (in)
        (set-port-position! in from)
        (let ([bytes (get-bytevector-n in count)]) (if (eof-object? bytes) (bytevector) bytes)))))

  (define (decoded bytes)
    (bytevector->string bytes
      (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace))))

  ;; How many of the last bytes begin a character that is not whole yet.
  (define (unfinished bytes)
    (let ([n (bytevector-length bytes)])
      (let loop ([back 1])
        (if (or (> back 3) (> back n))
            0
            (let ([b (bytevector-u8-ref bytes (- n back))])
              (cond
                [(< b #x80) 0]
                [(< b #xC0) (loop (+ back 1))]
                [(< back (cond [(< b #xE0) 2] [(< b #xF0) 3] [else 4])) back]
                [else 0]))))))

  (define most-shown 65536)

  ;; Shows what came after the byte SHOWN, and gives how far that went.
  (define (show! call folder shown)
    (let* ([size (size-of folder)] [from (max shown (- size most-shown))]
           [bytes (if (< from size) (bytes-of folder from (- size from)) (bytevector))]
           [n (- (bytevector-length bytes) (unfinished bytes))])
      (when (> n 0) (call-progress! call (decoded (bytevector-truncate! bytes n))))
      (+ from n)))

  ;; What is more than this would not fit in memory for every session at once.
  (define most-kept (* 8 1024 1024))
  ;; A command that writes without end would fill the disk, after which
  ;; nothing of any session can be saved. In bytes.
  (define most-output (make-parameter (* 1024 1024 1024)))

  (define (whole-output folder)
    (let ([size (size-of folder)] [half (div most-kept 2)])
      (if (<= size most-kept)
          (decoded (bytes-of folder 0 size))
          (format "~a\n[~a bytes are left out here, and are not kept]\n~a"
            (decoded (bytes-of folder 0 half)) (- size most-kept)
            (decoded (bytes-of folder (- size half) half))))))

  (define (output-and folder note)
    (let* ([text (whole-output folder)] [n (string-length text)])
      (string-append text
        (if (or (= n 0) (char=? (string-ref text (- n 1)) #\newline)) "" "\n") note)))

  (define (exited folder code)
    (define details (list (cons "exit-status" code)))
    (cond
      [(not (= code 0)) (failed (output-and folder (format "[exit status ~a]" code)) details)]
      [(= (size-of folder) 0) (done "(no output)" details)]
      [else (done (whole-output folder) details)]))

  (define (why-stop folder limit deadline limited?)
    (cond
      [(and (> (monotonic-milliseconds) deadline) (limited?))
       (format "it ran longer than ~a seconds. Give a longer timeout if it needs one" limit)]
      [(> (size-of folder) (most-output)) (format "it wrote more than ~a bytes" (most-output))]
      [else #f]))

  (define (in-doubt folder what)
    (unknown
      (output-and folder
        (format "[~a The output above is what it wrote. It may have done part of its work: check before running it again.]"
          what))))

  ;; OWN is the process, or #f when an earlier engine started it. not-started
  ;; when the command never ran, and now cannot.
  (define (wait call folder data own)
    (define limit (cdr (assoc "timeout" data)))
    ;; Whoever waits for this session would otherwise wait for a server too.
    (define (awaited?) (or (session-parent (call-session call)) (session-setting (call-session call) 'unattended)))
    (define (limited?) (or (cdr (assoc "asked" data)) (not (call-in-background? call)) (awaited?)))
    ;; Chez's monotonic clock begins with its process, so only the time of day
    ;; tells how long a command had run under another.
    (define ran (if own 0 (max 0 (- (seconds-now) (cdr (assoc "began" data))))))
    (define deadline (+ (monotonic-milliseconds) (* 1000 (max 0 (- limit ran)))))
    (define (stop-and-tell why)
      (stop! folder)
      (failed (output-and folder (format "[The command was stopped: ~a.]" why))
        (list (cons "stopped" why))))
    (define (claimed?) (guard (c [(i/o-error? c) #f]) (mkdir (claim folder)) #t))
    (define (running?) (and own (not (process-status own))))
    (define (rest!)
      (if (running?) (process-wait own (milliseconds 50)) (sleep (milliseconds 50))))
    (if (and (not own) (claimed?))
        'not-started
        (let loop ([shown 0])
          (let* ([shown (show! call folder shown)] [gone? (and (not (running?)) (ended? folder))])
            (cond
              ;; Read after the look at the lock, as it is written before the
              ;; lock goes.
              [(exit-code folder) => (lambda (code) (exited folder code))]
              [(file-exists? (stopped folder)) (stop-and-tell (read-text (stopped folder)))]
              [(file-exists? (cancelled folder))
               (stop! folder)
               (in-doubt folder "The command was stopped.")]
              [gone? (in-doubt folder "The command was started and was then killed.")]
              [(why-stop folder limit deadline limited?)
               => (lambda (why)
                    ;; The disk may be full, of this command's output even.
                    (guard (c [(i/o-error? c) (void)]) (write-text (stopped folder) why))
                    (stop-and-tell why))]
              [else (rest!) (loop shown)])))))

  (define usual-seconds 600)

  (define (start call)
    (define command (call-argument call "command"))
    (define asked (call-argument call "timeout"))
    (define timeout (or asked (session-setting (call-session call) 'command-time) usual-seconds))
    (cond
      [(not (string? command)) (failed "command must be a string")]
      [(not (and (real? timeout) (> timeout 0))) (failed "timeout must be a number of seconds")]
      [else
       (let* ([try (new-try call)] [folder (in (call-work-folder call) try)]
              [words (wrapped-command call (list "bash" "-c" command))]
              [data (list (cons "try" try) (cons "timeout" timeout) (cons "asked" (and asked #t))
                (cons "began" (seconds-now)) (cons "boot" (boot-id)))])
         (prepare! folder)
         (intend! call data)
         (if (file-exists? (cancelled folder))
             (not-run "This was stopped before it began.")
             (let ([process (spawn! call folder words)])
               (when (eq? (call-argument call "background") #t) (call-background! call))
               (wait call folder data process))))]))

  (define (try-folder call data) (in (call-work-folder call) (cdr (assoc "try" data))))

  (define (settle call data)
    (let ([folder (try-folder call data)])
      (cond
        [(not (file-exists? (in folder "status")))
         (unknown
           "The folder that held this command's state is gone, so it is not known whether it ran.")]
        ;; The names of files that were made just before a power cut can be
        ;; lost, so what is not there proves nothing.
        [(not (equal? (cdr (assoc "boot" data)) (boot-id)))
         (cond
           [(not (file-exists? (output folder)))
            (unknown "The machine restarted, and it is not known whether the command had begun.")]
           [(exit-code folder) => (lambda (code) (exited folder code))]
           [else (in-doubt folder "The machine restarted while the command ran.")])]
        ;; It is made before the command is started.
        [(not (file-exists? (output folder))) 'not-started]
        [else (wait call folder data #f)])))

  (define (cancel call data)
    (let ([folder (try-folder call data)])
      ;; The disk may be full, or the call just ended.
      (guard (c [(i/o-error? c) (void)]) (write-text (cancelled folder) ""))
      (when (file-exists? (output folder)) (stop! folder))))

  (define bash-tool
    (make-agent-tool "bash"
      "Runs a command with bash in the session's folder, and gives its output and its exit status. A command is stopped after ten minutes unless timeout says otherwise. With background you go on while it runs, for as long as it takes, and are told when it ends."
      '(("type" . "object")
        ("properties"
          ("command" ("type" . "string") ("description" . "The command"))
          ("timeout" ("type" . "number") ("description" . "Seconds after which to stop it"))
          ("background" ("type" . "boolean") ("description" . "Whether to go on while it runs, as for a server")))
        ("required" . #("command")))
      start settle cancel '((touches (action . bash) (commands "command")))))

  (define (add-bash!)
    (register-setting! 'command-time '(session message) (lambda (seconds) (and (real? seconds) (> seconds 0))))
    (register-tool! bash-tool)))
