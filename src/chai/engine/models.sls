;;; What is known of the models of each provider that there is.
(library (chai engine models)
  (export known-models)
  (import (chezscheme) (ai) (chai engine json) (chai engine registry))

  (define (known-models registry)
    (define (described provider)
      (lambda (model)
        (object (field "provider" provider) (field "name" (model-id model)) (optional "window" (model-window model))
          (field "efforts" (list->vector (map symbol->string (model-efforts model)))))))
    (apply append
      (map (lambda (p) (map (described (car p)) (provider-models (cdr p)))) (registered registry 'provider)))))
