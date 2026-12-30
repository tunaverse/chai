#!chai
(plugin agent-loop)
(import (chai) (sessions) (models) (tools))

;; What comes next is read from the session's records each time, so a session that was cut off goes on as any other.
(define (live s)
  (let ([step (sessions:next-step s)])
    (case (car step)
      [(ask) (models:reply! s (tools:offered))]
      [(run) (tools:run-calls! s (cdr step))]
      [(stop) (tools:stop-calls! s (cdr step))]
      [(make-room) (sessions:make-room! s)]
      [(end) (sessions:end-turn! s (cadr step))]
      [(rest) (sessions:wait-for-work s)]))
  (live s))

(override-set! sessions:drive live)
