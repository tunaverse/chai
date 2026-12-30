#!chai
(plugin bash)
(import (chai) (sessions) (sessions places) (tools) (options) (timers) (host))
(import (except (process) &system-error))

(options:define-option seconds 600 (lambda (v) (and (real? v) (> v 0)))
  "How long a command may take that runs in the foreground. Time that the computer sleeps does not count.")
(options:define-option shown 30000 (lambda (v) (and (fixnum? v) (> v 0)))
  "How many bytes of a command's output, the last ones, the model is shown.")
(options:define-option days-output-kept 30 (lambda (v) (and (real? v) (>= v 0)))
  "Days after which the file of a command's output is removed. The records keep what the model was shown.")

;; A command runs under a small shell of its own, in a session of its own,
;; and leaves its output and its exit status behind, so that whoever reads
;; them need not be the Chai that started it. Making the link claim is
;; atomic, so exactly one of this shell and a later Chai that finds the call
;; unsettled gets it, and it says which, as that Chai can end too.
;;
;; The command runs only when it is told go, once the claim is on the disk:
;; else a loss of power could forget that it ran. It goes into the control
;; group that was made for it, so that what it leaves running can be found.
;; The notes are links, which need no room of their own on a full disk.
(define %runner "
  ln -s $$ \"$1/pid\"
  ln -s shell \"$1/claim\" 2>/dev/null || exit 125
  if ! read -r go || [ \"$go\" != go ]; then ln -s unrun \"$1/unrun\"; exit 125; fi
  [ -z \"$2\" ] || echo $$ 2>/dev/null > \"$2/cgroup.procs\"
  folder=\"$1\"; shift 2
  \"$@\" < /dev/null
  status=$?
  ln -s $status \"$folder/status\"
  exit $status")

(define (%in folder name) (string-append folder "/" name))
(define (%folder call)
  (format "~a/calls/~a/~a" sessions:folder (sessions:id (tools:call-session call)) (tools:call-id call)))

;; Each try has a folder of its own, as the shell of an earlier one can
;; still be on its way to the claim there.
(define (%last-try folder)
  (let loop ([n 0]) (if (file-exists? (%in folder (number->string (+ n 1)))) (loop (+ n 1)) n)))
(define (%try-folder call) (%in (%folder call) (number->string (%last-try (%folder call)))))

(define (%number-in folder name)
  (let ([path (%in folder name)]) (and (file-symbolic-link? path) (string->number (host-read-link path)))))
(define (%output folder) (%in folder "output"))

(define (%claimed? folder)
  (let ([claim (%in folder "claim")])
    (or (= 0 (make-link "chai" claim)) (equal? (host-read-link claim) "chai"))))
(define %c-kill (begin (load-shared-object #f) (foreign-procedure "kill" (int int) int)))
(define %exclusive-at-once 6)
(define (%lock! port) (= 0 (flock! (port-file-descriptor port) %exclusive-at-once)))

;; A lock belongs to the open file, so it lasts until the last process that
;; has the output open has ended, whoever started it. NFS locks only a file
;; that is open for writing. Gives that, and how long the output is.
(define (%look folder)
  (if (file-exists? (%output folder))
      (call-with-port (open-file-output-port (%output folder) (file-options no-create no-truncate))
        (lambda (port) (values (%lock! port) (port-length port))))
      (values #t 0)))
(define (%ended? folder) (let-values ([(ended? size) (%look folder)]) ended?))

;;; Control groups, where this process may make them: on Linux, when its own group is handed to it.

(define %linux? (and (memq (machine-type) '(a6le ta6le arm64le tarm64le)) #t))

(define %own-group
  (and %linux?
       (guard (c [(i/o-error? c) #f])
         (let find ([lines (call-with-input-file "/proc/self/cgroup"
                             (lambda (in)
                               (let read ([found '()])
                                 (let ([line (get-line in)])
                                   (if (eof-object? line) found (read (cons line found)))))))])
           (cond
             [(null? lines) #f]
             [(and (> (string-length (car lines)) 3) (string=? (substring (car lines) 0 3) "0::"))
              (string-append "/sys/fs/cgroup" (substring (car lines) 3 (string-length (car lines))))]
             [else (find (cdr lines))])))))

;; "" where none can be made.
(define (%make-group)
  (if %own-group
      (let ([path (format "~a/chai-command-~a-~a-~a" %own-group (get-process-id) (get-thread-id)
                    (time-nanosecond (current-time 'time-monotonic)))])
        (guard (c [(i/o-error? c) ""]) (mkdir path) path))
      ""))

(define (%spawn! call folder)
  (let ([port (host-open-new-file (%output folder) #o600 (buffer-mode none))] [group (%make-group)])
    (unless (string=? group "") (make-link group (%in folder "group")))
    (let ([process
           (dynamic-wind
             void
             (lambda ()
               (%lock! port)
               (spawn-process "/bin/sh"
                 (list "-c" %runner "sh" folder group "bash" "-c" (tools:argument call "command"))
                 (process-options [new-session #t]
                   [directory (or (sessions:about (tools:call-session call) "folder") (getenv "HOME"))]
                   [environment (tools:environment)]
                   [stdin 'pipe] [stdout port] [stderr 'stdout])))
             (lambda () (close-port port)))])
      ;; A shell whose input ends without a go runs nothing, whatever kept the go from it.
      (dynamic-wind
        void
        (lambda ()
          (let wait ([ms 1])
            (unless (or (file-symbolic-link? (%in folder "claim")) (process-status process))
              (sleep (make-time 'time-duration (* ms 1000000) 0))
              (wait (min 20 (* ms 2)))))
          (sync! folder)
          ;; A command that was killed meanwhile reads no line.
          (guard (c [(i/o-error? c) (void)])
            (put-bytevector (process-stdin process) (string->utf8 "go\n"))
            (flush-output-port (process-stdin process))))
        (lambda () (guard (c [(i/o-error? c) (void)]) (close-port (process-stdin process)))))
      process)))

;;; What a command leaves running

(define (%read-file path)
  (guard (c [(i/o-error? c) #f])
    (call-with-input-file path (lambda (in) (let ([text (get-string-all in)]) (if (eof-object? text) "" text))))))

(define (%pids-under folder) (if (file-directory? folder) (filter fixnum? (map string->number (directory-list folder))) '()))

;; The state, the parent and the session of a process, which follow its name, in parentheses and of any characters.
(define (%stat pid)
  (let ([text (%read-file (format "/proc/~a/stat" pid))])
    (and text
         (let find ([i (- (string-length text) 1)])
           (if (char=? (string-ref text i) #\))
               (let ([in (open-input-string (substring text (+ i 2) (string-length text)))])
                 (let* ([state (read in)] [parent (read in)] [group (read in)] [session (read in)])
                   (vector pid state parent session)))
               (find (- i 1)))))))

;; Those of STATS that BELONG? takes, and their children and theirs.
(define (%with-children stats belong?)
  (let grow ([found (map (lambda (s) (vector-ref s 0)) (filter belong? stats))])
    (let ([more (filter (lambda (s) (and (memv (vector-ref s 2) found) (not (memv (vector-ref s 0) found)))) stats)])
      (if (null? more) found (grow (append (map (lambda (s) (vector-ref s 0)) more) found))))))

(define (%holds? pid file)
  (guard (c [(not (cancelled? c)) #f])
    (let ([fds (format "/proc/~a/fd" pid)])
      (exists (lambda (fd)
                (guard (c [(not (cancelled? c)) #f]) (equal? (host-read-link (string-append fds "/" fd)) file)))
        (directory-list fds)))))

(define (%group-of folder)
  (let ([link (%in folder "group")]) (and (file-symbolic-link? link) (host-read-link link))))

;; The processes of the command of the try FOLDER that run: those of its control group and of its session and the
;; children of those; and, when HELD?, those that have its output open. That takes long to look for, so it is done once the others are gone, or
;; with NOW?, as for what writes too much, at once. Elsewhere than on Linux only whether its process group is there, as
;; the number of the group, negative.
(define (%left-running folder held? now?)
  (let ([leader (%number-in folder "pid")] [own (get-process-id)])
    (cond
      [(not leader) '()]
      [(not %linux?) (if (= 0 (%c-kill (- leader) 0)) (list (- leader)) '())]
      [else
       (let* ([group (%group-of folder)]
              [grouped (cond
                         [(and group (%read-file (string-append group "/cgroup.procs")))
                          => (lambda (text)
                               (let ([in (open-input-string text)])
                                 (let read-all ([found '()])
                                   (let ([pid (read in)]) (if (eof-object? pid) found (read-all (cons pid found)))))))]
                         [else '()])]
              [stats (fold-right (lambda (pid found)
                                   (let ([s (%stat pid)])
                                     (if (and s (not (eq? (vector-ref s 1) 'Z)) (not (= pid own))) (cons s found) found)))
                       '() (%pids-under "/proc"))]
              [members (%with-children stats
                         (lambda (s) (or (eqv? (vector-ref s 3) leader) (memv (vector-ref s 0) grouped))))])
         (cond
           [(or (and (pair? members) (not now?)) (not held?) (%ended? folder) (not (file-exists? (%output folder))))
            members]
           [else
            (let ([output (host-real-path (%output folder))])
              (fold-right (lambda (s found)
                            (let ([pid (vector-ref s 0)])
                              (if (or (memv pid members) (%holds? pid output)) (cons pid found) found)))
                '() stats))]))])))

(define (%name pid)
  (cond
    [(< pid 0) "processes of its group"]
    [else
     (let ([name (%read-file (format "/proc/~a/comm" pid))])
       (format "~a (~a)" (if (and name (> (string-length name) 0)) (substring name 0 (- (string-length name) 1)) "?")
         pid))]))

;; Stops what is left, and gives what it was.
;; The process PID and those below it, which the system tells at once, unlike who else there is.
(define (%tree pid)
  (let* ([text (%read-file (format "/proc/~a/task/~a/children" pid pid))]
         [children (if text
                       (let ([in (open-input-string text)])
                         (let read-all ([found '()])
                           (let ([child (read in)]) (if (eof-object? child) found (read-all (cons child found))))))
                       '())])
    (cons pid (apply append (map %tree children)))))

(define (%stop-left! folder held? now?)
  ;; What writes without end is stopped before anything else is looked at: its group, and, while its shell is there,
  ;; all below that, those in sessions of their own too.
  (let ([leader (%number-in folder "pid")])
    (when (and leader held? %linux?)
      (%c-kill (- leader) 19)
      (for-each (lambda (pid) (%c-kill pid 19)) (%tree leader))))
  (let again ([left (%left-running folder held? now?)] [tries 0] [names '()])
    (cond
      [(or (null? left) (> tries 40))
       (let ([group (%group-of folder)]) (when group (delete-directory group)))
       (reverse names)]
      [else
       (let ([found (fold-left (lambda (names pid)
                                 (let ([name (%name pid)]) (if (member name names) names (cons name names))))
                      names left)])
         (for-each (lambda (pid) (%c-kill pid 9)) left)
         (sleep (make-time 'time-duration 5000000 0))
         (again (%left-running folder held? now?) (+ tries 1) found))])))

(define (%left-note names)
  (if (null? names)
      ""
      (format "\n[What the command left running was stopped: ~{~a~^, ~}. A server is to be run in the background.]"
        names)))

(define (%tail folder)
  (if (file-exists? (%output folder))
      (call-with-port (host-open-regular-file (%output folder))
        (lambda (in)
          (let* ([size (port-length in)] [from (max 0 (- size (shown)))])
            (set-port-position! in from)
            (let* ([bytes (get-bytevector-n in (shown))]
                   [text (if (eof-object? bytes) "(no output)\n"
                             (bytevector->string bytes
                               (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace))))])
              (if (> from 0) (format "[The first ~a bytes are only in ~a]\n~a" from (%output folder) text) text)))))
      "(its output is no longer kept)\n"))

(define (%signal! folder number)
  (let ([pid (%number-in folder "pid")])
    ;; While the lock is held some process of the command remains, so the number of its group cannot have been given to
    ;; another program.
    (when (and pid (not (%ended? folder))) (%c-kill (- pid) number))))

(define (%amount bytes)
  (if (>= bytes (* 1024 1024)) (format "~a MB" (div bytes (* 1024 1024))) (format "~a bytes" bytes)))

;; What a command left running writes on after its call has its result, and after Chai has begun anew.
(define (%watch-output! folder most)
  (fork-task
    (lambda (restore)
      (let loop ()
        (let-values ([(ended? size) (%look folder)])
          (cond
            [ended? (void)]
            [(> size most) (%stop-left! folder #t #t)]
            [else (sleep (make-time 'time-duration 100000000 0)) (loop)]))))))

(define (%monotonic)
  (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1000000000))))

;; Whether the disk has no room for output.
(define (%full? folder)
  (guard (c [(not (cancelled? c)) #f]) (< (file-system-space-available (host-file-system-space folder)) 65536)))

(define (%wait call folder process)
  (define most (tools:most-output))
  (define (exit-code) (let ([s (and process (process-status process))]) (and s (exit-status-code s))))
  ;; USED counts a second at most for each look, so that a computer that slept does not end a command.
  (let loop ([ms 5] [used 0] [looked (%monotonic)] [before 0] [full? #f])
    (let*-values ([(ended? size) (%look folder)]
                  ;; The status is written before the lock goes, so it is looked at after it.
                  [(status) (or (%number-in folder "status") (and ended? (exit-code)))])
      (define now (%monotonic))
      (define total (+ used (min 1 (- now looked))))
      (define lost? (or full? (%full? folder)))
      (define (lost-note) (if lost? "\n[The disk was full while this ran: output may have been lost.]" ""))
      (define (again)
        ;; Output that grows fast is looked at often, so that little more than may be is written.
        (let ([ms (if (> (- size before) (div most 32)) 1 (min 20 (* ms 2)))])
          (sleep (make-time 'time-duration (* ms 1000000) 0))
          (loop ms total now size lost?)))
      (define (running?) (and process (not (process-status process))))
      (cond
        [(and status (not ended?) (running?)) (again)]
        ;; The command's end is its shell's. Then whatever it left is stopped.
        [status
         (let ([left (%stop-left! folder (not ended?) #f)])
           (tools:make-outcome (if (= status 0) "done" "failed")
             (format "~a[exit status ~a]~a~a" (%tail folder) status (%left-note left) (lost-note)) '()
             `(("exit-status" . ,status))))]
        ;; Its shell has not been buried yet, which will say how it ended.
        [(and ended? (running?)) (again)]
        ;; It was never told to go.
        [(and ended? (file-symbolic-link? (%in folder "unrun"))) (%run call)]
        ;; Also one that the watch over its output ended.
        [(> size most)
         (unless ended? (%stop-left! folder #t #t))
         (tools:failed (format "~a[The command was stopped as its output passed ~a.]~a" (%tail folder) (%amount most)
                         (lost-note)))]
        [ended?
         (let ([left (%stop-left! folder #f #f)])
           (tools:make-outcome "unknown"
             (format "~a[The command was killed before its end. It may have done part of its work.]~a~a" (%tail folder)
               (%left-note left) (lost-note))))]
        ;; Its shell is gone without a note of how, and something else has the output still.
        [(and process (process-status process)) (%stop-left! folder #t #f) (again)]
        [(and (not (tools:argument call "background")) (> total (seconds)))
         (%stop call)
         (tools:failed (format "~a[The command was stopped after ~a seconds.]~a" (%tail folder) (seconds) (lost-note)))]
        [else (again)]))))

(define (%go-on call folder process)
  (when (tools:argument call "background")
    (let ([pid (if process (process-id process) (%number-in folder "pid"))])
      (tools:background! call
        (format "It runs in the background as ~a, and you will be told of its end. Its output is in ~a.~@[ To stop it: \
                 kill -- -~a~]"
          (tools:call-id call) (%output folder) pid))))
  (%wait call folder process))

(define (%run call)
  (let ([folder (%in (%folder call) (number->string (+ 1 (%last-try (%folder call)))))])
    (make-folders! folder)
    (%go-on call folder (%spawn! call folder))))

(define (%resume call)
  (let ([folder (%try-folder call)])
    (if (or (= 0 (%last-try (%folder call))) (%claimed? folder))
        (%run call)
        (%go-on call folder #f))))

(define (%stop call)
  (let ([folder (%try-folder call)])
    (when (and (> (%last-try (%folder call)) 0) (not (%claimed? folder)))
      (%signal! folder 15)
      (let loop ([n 100])
        (cond
          [(%ended? folder) (void)]
          [(= n 0) (%signal! folder 9)]
          [else (sleep (make-time 'time-duration 10000000 0)) (loop (- n 1))]))
      ;; And what went into a session of its own.
      (%stop-left! folder (not (%ended? folder)) #f))))

;;; What commands of the past left

;;; The output so far, in pieces

(define %most-of-a-piece (* 64 1024))

;; How many of the BYTES end within a character: a piece stops before it, and the next begins with it.
(define (%unfinished bytes)
  (define n (bytevector-length bytes))
  (let back ([i 1])
    (cond
      [(or (> i 3) (> i n)) 0]
      [else
       (let ([byte (bytevector-u8-ref bytes (- n i))])
         (cond
           ;; Not the first byte of a character.
           [(= (fxand byte #xc0) #x80) (back (+ i 1))]
           [(> (cond [(>= byte #xf0) 4] [(>= byte #xe0) 3] [(>= byte #xc0) 2] [else 1]) i) i]
           [else 0]))])))

(define (%piece session call from)
  (let* ([folder (format "~a/calls/~a/~a" sessions:folder session call)] [n (%last-try folder)])
    (and (> n 0)
         (let* ([try (%in folder (number->string n))] [ended? (%ended? try)])
           (and (file-exists? (%output try))
                (call-with-port (host-open-regular-file (%output try))
                  (lambda (in)
                    (let* ([size (port-length in)] [from (min from size)])
                      (set-port-position! in from)
                      (let* ([got (get-bytevector-n in %most-of-a-piece)]
                             [bytes (if (eof-object? got) (make-bytevector 0) got)]
                             [length (bytevector-length bytes)]
                             ;; What an ended command left unfinished stays so.
                             [keep (- length (if (and ended? (= (+ from length) size)) 0 (%unfinished bytes)))]
                             [piece (make-bytevector keep)])
                        (bytevector-copy! bytes 0 piece 0 keep)
                        `(("text" . ,(bytevector->string piece
                                       (make-transcoder (utf-8-codec) (eol-style none) (error-handling-mode replace))))
                          ("from" . ,from) ("to" . ,(+ from keep))
                          ("done" . ,(and ended? (= (+ from keep) size)))))))))))))

(define (%entries folder)
  (if (file-directory? folder) (map (lambda (name) (%in folder name)) (directory-list folder)) '()))

;; A command that still writes is watched, and the output of one that ended long ago is removed. Search writes what it
;; finds beside them.
(define (%sweep! most days)
  (define before (- (time-second (current-time 'time-utc)) (* days 86400)))
  (define (old! path)
    (when (and (file-exists? path) (< (time-second (file-modification-time path)) before))
      (delete-file path)))
  (for-each
    (lambda (call)
      (guard (c [(not (cancelled? c)) (report c)])
        (old! (%in call "found"))
        (for-each
          (lambda (try)
            (when (file-directory? try)
              (cond
                [(%ended? try)
                 ;; One that a kill left unused is empty, and only an empty one can be removed.
                 (let ([group (%group-of try)]) (when group (delete-directory group)))
                 (old! (%output try))]
                ;; What a command that has ended left, and Chai did not live to stop.
                [(%number-in try "status") (%stop-left! try #t #f)]
                [else (%watch-output! try most)])))
          (%entries call))))
    (apply append (map %entries (%entries (%in sessions:folder "calls"))))))

(define (%sweep-aside!)
  (let ([most (tools:most-output)] [days (days-output-kept)])
    (fork-task (lambda (restore) (%sweep! most days)))))
(tools:add! "bash"
  "Runs a command with bash in the session's folder, and gives its output and exit status. With background you go on \
   while it runs, and are told of its end. Whatever a command leaves running when it ends is stopped: run a server that \
   is to stay as a background command of its own."
  '(("command" "string" "The command")
    ("background" "boolean" "Whether to go on while it runs" optional))
  %run %resume %stop)
(advice-add! tools:output
  (lambda (next session call from) (or (%piece session call from) (next session call from))))

(timers:run-after 1 %sweep-aside! 86400)
