;;; What is known of the models of each provider that there is.
(library (chai engine models)
  (export known-models window-of)
  (import (chezscheme) (ai) (chai engine json) (chai engine registry))

  (define (described model)
    (object (field "name" (model-id model)) (optional "window" (model-window model))
      (field "efforts" (list->vector (map symbol->string (model-efforts model))))))

  ;; As its plugin says, and for what that leaves out as chez-ai knows it.
  (define (completed provider)
    (lambda (model)
      (let ([known (find-model provider (json-ref model "name"))])
        ;; An empty list among settings is that of an empty object.
        (replace-fields (if known (described known) (field "efforts" '#()))
          (map (lambda (f) (if (null? (cdr f)) (cons (car f) '#()) f))
               (remp (lambda (f) (memq (cdr f) '(#f null))) model))))))

  (define (models-of registry name)
    (let ([provider (find-provider registry name)] [offered (offered-models registry name)])
      (if offered (map (completed provider) offered) (map described (provider-models provider)))))

  (define (known-models registry)
    (apply append
      (map (lambda (p) (map (lambda (model) (append (field "provider" (car p)) model)) (models-of registry (car p))))
           (registered registry 'provider))))

  ;; In tokens, or #f when it is not known.
  (define (window-of registry name model)
    (define provider (and name (find-provider registry name)))
    (define (named? m) (equal? (json-ref m "name") model))
    (and provider model
         (let ([offered (find named? (or (offered-models registry name) '()))])
           (if offered
               (json-ref ((completed provider) offered) "window")
               (let ([known (find-model provider model)]) (and known (model-window known))))))))
