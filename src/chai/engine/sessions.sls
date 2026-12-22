(library (chai engine sessions)
  (export child-session create-child-session! session-present? send-message! cancel-session!
    wait-for-session session-last-reply save-plugin-data! plugin-data
    child-id spent->json last-words turn-ending)
  (import (chezscheme) (ai) (chai engine json) (chai engine errors) (chai engine files) (chai engine settings) (chai engine state)
    (chai engine storage) (chai engine store) (chai engine registry) (chai engine core))

  (define most-depth 3)

  (define (check-session who session)
    (unless (session? session) (assertion-violationf who "~s is not a session" session)))
  (define (check-text who value)
    (unless (string? value) (assertion-violationf who "~s is not a string" value)))

  (define (state-of-session session) (state-of (session-engine session) (session-id session)))
  (define (store-of session) (engine-store (session-engine session)))

  ;; It follows from the call's, so that a call that is run again finds the
  ;; session it made.
  (define (child-id session call) (string-append session "." call))

  (define (child-session call)
    (let ([parent (call-session call)])
      (make-session (session-engine parent) (child-id (session-id parent) (call-id call))
        (session-folder parent))))

  (define (session-present? session)
    (check-session 'session-present? session)
    (stored-session-exists? (storage (store-of session)) (session-id session)))

  (define (depth engine state)
    (let ([parent (state-parent state)])
      (if parent (+ 1 (depth engine (state-of engine (car parent)))) 0)))

  (define create-child-session!
    (case-lambda
      [(call) (create-child-session! call '())]
      [(call settings)
       (define who 'create-child-session!)
       (define child (child-session call))
       (define engine (session-engine child))
       (define given (settings->json settings))
       (unless given (assertion-violationf who "~s is not a list of settings" settings))
       (unless (session-present? child)
         (let ([problem
                (settings-problem given
                  (lambda (name) (find-provider (engine-registry engine) name)))]
               [parent (state-of-session (call-session call))])
           (when problem (error who problem))
           (when (>= (depth engine parent) most-depth)
             (errorf who "sessions can be nested no deeper than ~a" most-depth))
           (engine-save! engine (session-id child) 0
             (draft "created"
               (object (field "folder" (call-folder call)) (field "environment" (session-environment parent))
                 (field "parent"
                   (object (field "session" (session-id (call-session call)))
                     (field "call" (call-id call))))))
             (draft "settings"
               (replace-fields
                 (without-fields (state-settings parent) '("name" "environment" "archived"))
                 (settings-to-save engine given))))))
       child]))

  ;; With the REQUEST of an earlier message nothing is sent, so a call that is
  ;; run again can send again.
  (define send-message!
    (case-lambda
      [(session content) (send-message! session content #f)]
      [(session content request)
       (check-session 'send-message! session)
       (when request (check-text 'send-message! request))
       (let-values ([(parts files) (content->parts content)])
         (engine-save! (session-engine session) (session-id session) #f
           (draft "user-message"
             (object (field "parts" parts) (field "mode" "follow-up") (field "author" "agent"))
             request files)))
       (wake-session! (session-engine session) (session-id session))]))

  ;; Names the turn, so that who asks again to cancel it is told what this took.
  (define (turn-ending type s request)
    (draft type
      (object (field "turn" (state-turn s))
        (field "messages" (list->vector (map pending-id (state-pending s)))))
      request))

  (define (cancel-session! session)
    (check-session 'cancel-session! session)
    (when (session-present? session)
      (stop-turn! (session-engine session) (session-id session)
        (lambda (s)
          (cond
            [(and (state-open? s) (not (state-cancelled? s))) (list (turn-ending "cancel" s #f))]
            [(pair? (state-pending s)) (list (turn-ending "taken-back" s #f))]
            [else #f])))))

  ;; Waits until the session has nothing to do, and gives why its last turn
  ;; ended: done, cancelled, failed, refused, cut or step-limit; and what it
  ;; says of that, or #f.
  (define (wait-for-session session)
    (check-session 'wait-for-session session)
    (let ([store (store-of session)] [engine (session-engine session)] [id (session-id session)])
      (let loop ()
        (let ([version (version-of engine id)] [state (state-of engine id)])
          (cond
            [(not (idle? state))
             (wait-store! store (lambda () (not (= version (session-version store id)))))
             (loop)]
            [(state-ended state)
             => (lambda (ended)
                  (values (string->symbol (json-ref ended "reason")) (json-ref ended "message")))]
            [else (values 'cancelled #f)])))))

  (define (last-words state)
    (let ([reply (find (lambda (i) (eq? (item-kind i) 'reply)) (state-items state))])
      (and reply (reply-text (item-value reply)))))

  (define (session-last-reply session)
    (check-session 'session-last-reply session)
    (last-words (state-of-session session)))

  (define (spent->json state)
    (list->vector
      (map (lambda (e)
             (object (field "provider" (caar e)) (field "model" (cdar e))
               (map cons '("uncached" "cache-read" "cache-write" "output") (list-head (cdr e) 4))
               (optional "cost" (list-ref e 5))))
           (reverse (state-spent state)))))

  ;; Follows the branch: after a move it is as it was there.
  (define (save-plugin-data! session name value)
    (check-session 'save-plugin-data! session)
    (check-text 'save-plugin-data! name)
    (engine-save! (session-engine session) (session-id session) #f
      (draft "plugin-data" (object (field "name" name) (field "value" value))))
    (void))
  (define (plugin-data session name)
    (check-session 'plugin-data session)
    (check-text 'plugin-data name)
    (cond [(assoc name (state-data (state-of-session session))) => cdr] [else #f])))
