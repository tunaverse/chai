(library (chai engine next-step)
  (export next-step idle? work-left? compaction-point refusal-text)
  (import (chezscheme) (ai) (chai engine json) (chai engine state))

  (define image-size 4000)

  (define (parts-size parts)
    (apply + (map (lambda (part) (text-size (json-ref part "text"))) (items parts))))
  (define (text-size text) (if text (string-length text) image-size))

  (define (item-size i)
    (define value (item-value i))
    (case (item-kind i)
      [(user command news) (parts-size value)]
      [(result) (parts-size (vector-ref value 1))]
      [(instruction told left) (string-length value)]
      [(reply)
       (apply +
         (map (lambda (part)
                (cond
                  [(text? part) (string-length (text-content part))]
                  [(tool-call? part) (string-length (tool-call-arguments-text part))]
                  [else 0]))
              (reply-parts value)))]
      [else 0]))

  (define characters-per-token 7/2)
  (define tokens-kept 20000)

  ;; The item from which to keep all as it is: the earliest place that leaves
  ;; after it no more than what is to be kept, or than a third of the text;
  ;; else the latest one. A place is before a reply or what the user said, and
  ;; so never between a call and its result. #f when nothing would be left to
  ;; summarise.
  (define (compaction-point s)
    (define limit
      (min (* characters-per-token (or (state-setting s "compaction-keep") tokens-kept))
        (div (apply + (map item-size (state-items s))) 3)))
    (define (place? i) (memq (item-kind i) '(user reply)))
    (define (before? point) (lambda (i) (and (place? i) (< (item-n i) (item-n point)))))
    (let loop ([rest (state-items s)] [size 0] [point #f])
      (if (or (null? rest) (and point (> size limit)))
          (and point (exists (before? point) (state-items s)) point)
          (let ([size (+ size (item-size (car rest)))])
            (loop (cdr rest) size
              (if (and (place? (car rest)) (or (not point) (<= size limit)) (pair? (cdr rest)))
                  (car rest)
                  point))))))

  (define share-filled 85/100)

  ;; Whether the last request came so near to the model's window that room is
  ;; to be made before the vendor refuses one.
  (define (full? s)
    (define usage (state-usage s))
    (define (count name) (or (json-ref usage name) 0))
    (and usage (state-window s) (not (state-crowded? s))
         (not (equal? (state-setting s "compaction") "off"))
         (> (+ (count "uncached") (count "cache-read") (count "cache-write") (count "output"))
           (* (or (state-setting s "compaction-share") share-filled) (state-window s)))
         (compaction-point s)
         #t))

  (define refused-text "The user refused to let this run.")
  (define (refusal-text c)
    (let ([words (call-state-words c)]) (if words (string-append refused-text " They said: " words) refused-text)))
  (define cancelled-text "The user stopped the turn. This did not run.")
  (define cut-off-text "The turn was stopped, as its time was up. This did not run.")
  (define cut-text
    "Your reply reached the output limit before it was finished, so this did not run. Make the call again, with less in it.")

  (define (one-at-a-time? s name default)
    (string=? (or (state-setting s name) default) "one-at-a-time"))

  (define (joining-steers s)
    (let ([steers (filter steer? (state-pending s))])
      (if (and (pair? steers) (one-at-a-time? s "steering" "all")) (list (car steers)) steers)))

  ;; What the next turn begins with, in the order in which it was sent, or ()
  ;; when nothing begins one. Follow-ups go one a turn unless the user wants
  ;; otherwise: "then do this" must not merge with "then do that". Only those
  ;; with the same settings can go together, as a turn has one set of them.
  (define (starting-messages s)
    (define starter (find starts? (state-pending s)))
    (define others (remq starter (state-pending s)))
    (define together
      (if (and starter (not (steer? starter)) (not (one-at-a-time? s "follow-ups" "one-at-a-time")))
          (let loop ([rest (cdr (memq starter (state-pending s)))])
            (cond
              [(null? rest) '()]
              [(or (steer? (car rest)) (not (starts? (car rest)))) (loop (cdr rest))]
              [(equal? (own-settings (car rest)) (own-settings starter)) (cons (car rest) (loop (cdr rest)))]
              [else '()]))
          '()))
    (define steers (filter starts? (filter steer? others)))
    (define (taken? p)
      (or (eq? p starter) (not (starts? p)) (memq p together)
          (and (memq p steers) (not (one-at-a-time? s "steering" "all")))))
    (if (or starter (waking-news? s)) (filter taken? (state-pending s)) '()))

  ;; Everything that may happen now, or () when the session waits for the
  ;; user, or for what is already going on. Each is one of:
  ;;   (idle)
  ;;   (open-context WHY)        WHY: start, reload, or why it is stale
  ;;   (ask IDS NEWS WHEN)       show the model these messages and news, not
  ;;                             before WHEN
  ;;   (summarize WHEN)          make room in the context
  ;;   (summarize-branch WHEN)   what the move that waits leaves behind
  ;;   (cut-vendor-data)
  ;;   (check CALL)              a call nobody has looked at
  ;;   (start CALL)
  ;;   (settle CALL)             started: find out what became of it
  ;;   (cancel CALL)
  ;;   (finish CALL OUTCOME TEXT)
  ;;   (end-turn REASON MESSAGE)
  (define (next-step s)
    (define unfinished (open-calls s))
    (define (ids pending) (map pending-id pending))
    (define steers (joining-steers s))
    (define news (untold s))
    (define (fail message) `((end-turn "failed" ,message)))
    (define (call-step c)
      (case (call-state-status c)
        [(new) `((check ,c))]
        [(allowed) `((start ,c))]
        [(cut) `((finish ,c "not-run" ,cut-text))]
        [(denied) `((finish ,c "denied" ,(refusal-text c)))]
        [(started) `((settle ,c))]
        [else '()]))
    (define (alone? c) (json-ref (tool-named (call-state-name c) (state-tools s)) "alone"))
    ;; A call that another one made is looked after by that one.
    (define (call-steps)
      (define calls (remp call-state-by unfinished))
      (if (and (pair? calls) (alone? (car calls)))
          (call-step (car calls))
          (let loop ([rest calls])
            (if (or (null? rest) (alone? (car rest)))
                '()
                (append (call-step (car rest)) (loop (cdr rest)))))))
    (define (cancel-step c)
      (if (eq? (call-state-status c) 'started)
          `(cancel ,c)
          `(finish ,c "cancelled" ,(if (state-cut-off s) cut-off-text cancelled-text))))
    (define (ask takes when)
      (cond
        [(and (state-holding? s) (not (state-setting s "unattended"))) '()]
        [(not (state-context s)) '((open-context "start"))]
        [(state-stale s) `((open-context ,(state-stale s)))]
        [else `((ask ,(ids takes) ,news ,when))]))
    (define (has-vendor-data?)
      (exists (lambda (i) (and (eq? (item-kind i) 'reply) (> (item-n i) (state-cut s))))
        (state-items s)))
    (define (over-limit)
      (define steps (state-setting s "steps"))
      (define cost (state-setting s "cost"))
      (cond
        [(and steps (>= (state-steps s) steps)) (format "the turn reached its limit of ~a replies" steps)]
        [(and cost (state-cost s) (>= (state-cost s) cost)) (format "the turn reached its limit of $~a" cost)]
        [else #f]))
    (define failure (state-failure s))
    (cond
      [(and (state-cancelled? s) (null? unfinished))
       (if (state-cut-off s) `((end-turn "limit" ,(state-cut-off s))) '((end-turn "cancelled" #f)))]
      [(state-cancelled? s) (map cancel-step unfinished)]
      [(state-stopped? s) '()]
      [(pair? unfinished) (call-steps)]
      [(state-unknown? s)
       (if (state-setting s "unattended")
           (fail "it is not known what became of a tool call, and nobody is there to ask")
           '())]
      [(and failure (equal? (json-ref failure "kind") "vendor-data") (has-vendor-data?))
       '((cut-vendor-data))]
      [(and failure (not (state-retry-at s)))
       `((end-turn ,(if (equal? (json-ref failure "kind") "refusal") "refused" "failed")
           ,(json-ref failure "message")))]
      [(state-moving s) `((summarize-branch ,(state-retry-at s)))]
      [(and (equal? (state-wanted s) "summary") (compaction-point s))
       `((summarize ,(state-retry-at s)))]
      [(equal? (state-wanted s) "summary")
       (if (state-owed? s)
           (fail "the conversation is too long, and nothing in it can be summarised")
           '((open-context "reload")))]
      [(state-wanted s) '((open-context "reload"))]
      [(not (state-open? s))
       (let ([messages (starting-messages s)])
         (if (or (pair? messages) (waking-news? s)) (ask messages #f) '((idle))))]
      [(and (state-finished? s) (null? steers) (not (waking-news? s))) '((end-turn "done" #f))]
      [(full? s) `((summarize ,(state-retry-at s)))]
      [(or (pair? (state-calls s)) (state-owed? s) (pair? steers) (waking-news? s))
       (let ([limit (over-limit)])
         (if limit `((end-turn "limit" ,limit)) (ask steers (state-retry-at s))))]
      [(eq? (state-stop s) 'length)
       '((end-turn "cut" "the reply was cut at the output limit"))]
      [else '((end-turn "done" #f))]))

  (define (idle-step? steps) (and (pair? steps) (eq? (caar steps) 'idle)))
  (define (idle? s) (idle-step? (next-step s)))
  (define (work-left? s)
    (let ([steps (next-step s)]) (and (pair? steps) (not (idle-step? steps))))))
