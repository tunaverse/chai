#!chai
(plugin (sessions memory))
(import (chai) (sqlite) (scopes) (timers) (sessions database) (sessions conditions) (prefix (sessions state) state:))

;; waiters: procedures that let a paused task look again. live: the reply that comes in, #(its request's number, how
;; many pieces, the pieces, latest first), or #f. used: when somebody last wanted it. driving: the task that acts for it.
(define-record-type (%session %make-session session?)
  (nongenerative) (sealed #t)
  (fields id scope mutex (mutable state) (mutable live) (mutable waiters) (mutable used) (mutable driving)
    (mutable gone?)))

(define (id s) (%session-id s))
(define (state s) (%session-state s))

(define %mutex (make-mutex))
(define %sessions (make-hashtable string-hash string=?))
(define (%found id) (with-mutex %mutex (hashtable-ref %sessions id #f)))

;; The id of the session whose work this is, on the task that drives one and on the threads forked from it.
(define acting (make-thread-parameter #f))

(define (%monotonic) (time-second (current-time 'time-monotonic)))
(define (%used! s) (%session-used-set! s (%monotonic)))

(define %drive #f)
(define %opened #f)
(define %changed #f)

(define (%advance s r) (state:advance s (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (vector-ref r 4)))
(define (%replay id before records)
  (guard (c [(not (cancelled? c)) (errorf #f "session ~a is damaged: ~a" id (condition-text c))])
    (fold-left %advance before records)))

;; The writer's thread alone puts a session into the table, so that every record is either read then or given to the
;; session by the writer afterwards. Gives the session, and whether it is new there.
(define (%publish! id read)
  (suspend
    (lambda (resume)
      (%order!
        (lambda ()
          (guard (c [(not (cancelled? c)) (resume (lambda () (raise c)))])
            (let ([found (%found id)])
              (if found
                  (resume (lambda () (values found #f)))
                  (let* ([now (%replay id read (sessions/database:writer-records id (state:state-n read)))]
                         [s (%make-session id (scopes:make) (make-mutex) now #f '() (%monotonic) #f #f)])
                    (with-mutex %mutex (hashtable-set! %sessions id s))
                    (resume (lambda () (values s #t))))))))))))

(define (open id)
  "The session ID, which is read and gets its task when it was not in memory. Call it in a task of the main thread,
which waits while a long session is read."
  (let ([found (with-mutex %mutex
                 (let ([s (hashtable-ref %sessions id #f)])
                   (when s (%used! s))
                   s))])
    (if found
        found
        (let-values ([(how detail)
                      (join-task
                        (fork-task
                          (lambda (restore)
                            (hold-raise (lambda () (%replay id state:empty-state (sessions/database:records id 0)))))))])
          (unless (eq? how 'returned) (errorf #f "session ~a was not read" id))
          (let ([read (held-value (car detail))])
            (when (= (state:state-n read) 0) (errorf #f "there is no session ~a" id))
            ;; A session in the table without a task would stand still for ever.
            (call-with-cancellation-masked
              (lambda (restore)
                (let-values ([(s new?) (%publish! id read)])
                  (when new?
                    (parameterize ([scopes:current (%session-scope s)] [acting (%session-id s)]) (%opened s))
                    (%keep-driving! s))
                  s))))))))

;; What went wrong may pass, such as a full disk, and the records say where to go on.
(define (%drive-on s)
  (guard (c [(not (cancelled? c)) (report c)]) (%drive s))
  (timers:sleep 1)
  (%drive-on s))

;; A session's task can be ended from outside, as when the user frees the main thread from code that does not end, and
;; another then goes on for it.
(define (%keep-driving! s)
  (spawn-task
    (lambda (restore)
      (let again ()
        (unless (%session-gone? s)
          (let ([driving (spawn-task
                           (lambda (restore)
                             (parameterize ([scopes:current (%session-scope s)] [acting (%session-id s)])
                               (%drive-on s))))])
            (%session-driving-set! s driving)
            (join-task driving)
            (again)))))))

;; The writer takes a session out of the table, between two writes, so that every record is saved either before, and
;; seen here, or after, and then opens the session anew.
(define (%forget! s idle?)
  (%order!
    (lambda ()
      (when (with-mutex %mutex
              (and (idle? s) (begin (hashtable-delete! %sessions (id s)) (%session-gone?-set! s #t) #t)))
        (cancel-task (%session-driving s) 'forgotten)))))

(define (forget-idle! seconds kept?)
  "Takes out of memory each session that has been at rest for SECONDS and that KEPT? does not want."
  (define before (- (%monotonic) seconds))
  (define (idle? s)
    (and (< (%session-used s) before) (state:at-rest? (state s)) (null? (state:state-questions (state s)))
         (not (%session-live s)) (%session-driving s) (not (%session-gone? s))))
  (vector-for-each
    (lambda (s) (when (and (idle? s) (not (kept? s))) (%forget! s idle?)))
    (with-mutex %mutex (let-values ([(ids sessions) (hashtable-entries %sessions)]) sessions))))

(define (touch! s)
  "Lets whoever waits for the session S look again."
  (%used! s)
  (for-each (lambda (again) (again))
    (with-mutex (%session-mutex s) (let ([w (%session-waiters s)]) (%session-waiters-set! s '()) w)))
  (spawn-task (lambda (restore) (%changed s))))

(define (wait-until s ready?)
  "Pauses the current task until READY? gives true. It is asked again after each change of the session S."
  (unless (ready?)
    (suspend
      (lambda (resume)
        ;; On a processor with a weak memory model, as arm64, box-cas! can fail though the box holds what it is compared
        ;; with, and the task would then never be woken.
        (let* ([first (box #t)]
               [again (lambda ()
                        (let try ()
                          (cond
                            [(box-cas! first #t #f) (resume void)]
                            [(unbox first) (try)])))])
          (with-mutex (%session-mutex s) (%session-waiters-set! s (cons again (%session-waiters s))))
          (when (ready?) (again)))))
    (wait-until s ready?)))

(define (show! s asked text)
  "Shows TEXT as the next piece of the reply to the request ASKED, unless the session waits for another by now."
  (with-mutex (%session-mutex s)
    (when (eqv? asked (state:state-asked (state s)))
      (let ([live (%session-live s)])
        (%session-live-set! s
          (if (and live (eqv? (vector-ref live 0) asked))
              (vector asked (+ 1 (vector-ref live 1)) (cons text (vector-ref live 2)) (vector-ref live 3))
              (vector asked 1 (list text) 0))))))
  (%changed s))

(define (show-anew! s asked)
  (with-mutex (%session-mutex s)
    (let ([live (%session-live s)])
      (when (and live (eqv? (vector-ref live 0) asked))
        (%session-live-set! s (vector asked (vector-ref live 1) '() (vector-ref live 1)))))))

(define (live s asked seen)
  "The number of the request that is being answered; how many pieces of its reply there have been; how many came before
the text that follows, since the last time the reply was begun anew; and the text of the pieces after the first SEEN, or
of all when ASKED is another request. #f, 0, 0 and an empty text when none is."
  (let ([live (with-mutex (%session-mutex s) (%session-live s))])
    (if live
        (let* ([begun (vector-ref live 3)]
               [from (max begun (if (eqv? (vector-ref live 0) asked) seen 0))])
          (values (vector-ref live 0) (vector-ref live 1) (- from begun)
            (apply string-append (reverse (list-head (vector-ref live 2) (- (vector-ref live 1) from))))))
        (values #f 0 0 ""))))

;;; Saving. One thread writes, and what many ask it for at one time goes to the disk at once. Nobody sees a state before
;;; it is there.

(define %asked (make-condition))
;; Of the writer: records to save, and procedures that it is to call between two writes.
(define %orders '())

(define (%order! order)
  (with-mutex %mutex
    (set! %orders (cons order %orders))
    (condition-signal %asked)))

(define-record-type (%order %make-order %order?) (nongenerative) (sealed #t)
  (fields records once resume (mutable outcome)))

(define (save! once records)
  "RECORDS is called with a procedure that gives a session's state by its id, as it is once all before this is saved,
and returns lists of session, type, key and body; a copy of a record has its number and its time after them. They are
saved together
or not at all. ONCE is #f, or a pair of a session and a key: nothing is saved when the session has a record with that
key, so whoever is not sure that it was saved saves it again. Returns the records' numbers."
  (let ([outcome #f])
    (suspend
      (lambda (resume) (%order! (%make-order records once (lambda (o) (set! outcome o) (resume void)) #f))))
    (when (condition? outcome) (raise outcome))
    outcome))

;; Why saving has to be tried again, or #f: a client that comes later is told of it too.
(define %trouble #f)
(define (trouble) %trouble)

;; For what has happened already, or what a session cannot go on without: a full disk may have room again.
(define (save-patiently! once records)
  (let loop ([told? #f])
    (let ([saved (guard (c [(sqlite-error? c)
                            (set! %trouble (condition-text c))
                            (unless told? (report c))
                            #f])
                   (save! once records))])
      (cond
        [saved (set! %trouble #f) saved]
        [else (timers:sleep 1) (loop #t)]))))

;; The states after an order and its rows, or a raise when the order does not fit, which concerns nobody but who gave
;; it.
(define (%work-out order states)
  (define new states)
  (define (state-of id)
    (cond
      [(assoc id new) => cdr]
      [(%found id) => state]
      [else (%replay id state:empty-state (sessions/database:writer-records id 0))]))
  (define once (%order-once order))
  (define done? (and once (sessions/database:keyed? (car once) (cdr once))))
  (let loop ([records (if done? '() ((%order-records order) state-of))] [rows '()])
    (if (null? records)
        (values new (reverse rows))
        (let*-values ([(id type key body . copy) (apply values (car records))] [(before) (state-of id)])
          (sessions/database:check-record! type body #f)
          (let ([s (state:advance before (if (null? copy) (+ 1 (state:state-n before)) (car copy)) type key body)])
            (set! new (cons (cons id s) (remp (lambda (e) (string=? (car e) id)) new)))
            (loop (cdr records)
              (cons (list id (state:state-n s) type key body (and (pair? copy) (cadr copy))) rows)))))))

(define (%write! rows states)
  (for-each (lambda (r) (apply sessions/database:insert! r)) rows)
  (let distinct ([ids (map car rows)])
    (unless (null? ids)
      (let ([s (cdr (assoc (car ids) states))])
        (sessions/database:index! (car ids) (state:ref (state:state-about s) "parent") (not (state:at-rest? s))
          (state:expected? s) (length (remp state:question-answer (state:state-questions s)))
          (state:ref (state:state-about s) "title")))
      (distinct (remove (car ids) (cdr ids))))))

(define (%write-all! orders)
  (define states
    (guard (c [(sessions/database:damage? c) (sessions/database:refuse! 3 "is damaged: ~a" (condition-text c))]
              [#t (for-each (lambda (o) (%order-outcome-set! o c)) orders) '()])
      (sessions/database:transaction
        (lambda ()
          (fold-left
            (lambda (states order)
              (let-values ([(new rows)
                            (guard (c [(not (sessions/database:damage? c))
                                       (%order-outcome-set! order c)
                                       (values states '())])
                                         (%work-out order states))])
                (unless (null? rows) (%write! rows new))
                (unless (condition? (%order-outcome order)) (%order-outcome-set! order (map cadr rows)))
                new))
            '() orders)))))
  (for-each
    (lambda (e)
      (let ([s (%found (car e))])
        (when s
          (with-mutex (%session-mutex s)
            ;; Other threads read the state without the mutex, and must find it whole.
            (memory-order-release)
            (%session-state-set! s (cdr e))
            (unless (eqv? (state:state-asked (cdr e)) (and (%session-live s) (vector-ref (%session-live s) 0)))
              (%session-live-set! s #f))))))
    states)
  (for-each (lambda (o) ((%order-resume o) (%order-outcome o))) orders)
  (for-each
    (lambda (e)
      (let ([s (%found (car e))])
        (if s (touch! s) (spawn-task (lambda (restore) (open (car e)))))))
    states))

(define (start! drive opened changed)
  "Sets what runs a session, what is told of one that is read and of one that changed, and begins to write."
  (set! %drive drive)
  (set! %opened opened)
  (set! %changed changed)
  (fork-task
    (lambda (restore)
      (let loop ()
        (let-values ([(calls orders)
                      (partition procedure?
                        (with-mutex %mutex
                          (let wait () (when (null? %orders) (condition-wait %asked %mutex) (wait)))
                          (let ([orders (reverse %orders)]) (set! %orders '()) orders)))])
          (for-each (lambda (call) (call)) calls)
          (unless (null? orders) (%write-all! orders)))
        (loop)))))
