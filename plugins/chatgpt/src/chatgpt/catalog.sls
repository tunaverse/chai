#!chezscheme
(library (chatgpt catalog)
  (export fetch-models! catalog-due? load-catalogs!)
  (import (chezscheme) (json) (chatgpt accounts) (sessions places)
    (only (ai model) look-up-model read-models! model-window model-max-output model-inputs model-thinking
      model-efforts))

  ;; The plan's models of an account, as chez-ai reads a table of models.
  (define (%path name) (string-append (data-folder) "/chatgpt/" name ".models.json"))

  (define (catalog-due? name)
    "Whether the models of the account NAME were never asked for, or not for a day."
    (or (not (file-exists? (%path name)))
        (> (- (time-second (current-time 'time-utc)) (time-second (file-modification-time (%path name)))) 86400)))

  (define (%field object name)
    (let ([entry (and (pair? object) (assoc name object))]) (and entry (not (eq? (cdr entry) 'null)) (cdr entry))))

  ;; What the service leaves out of its list is what OpenAI's API says of the model of that name.
  (define (%entry model)
    (let* ([known (look-up-model "openai" (%field model "slug"))]
           [window (or (%field model "context_window") (and known (model-window known)))]
           [max-output (and known (model-max-output known))]
           [inputs (cond
                     [(%field model "input_modalities") => (lambda (inputs) inputs)]
                     [known (list->vector (map symbol->string (model-inputs known)))]
                     [else #f])]
           [levels (%field model "supported_reasoning_levels")]
           [efforts (list->vector
                      (filter (lambda (e) (member e '("none" "minimal" "low" "medium" "high" "xhigh" "max")))
                        (cond
                          [levels (map (lambda (level) (%field level "effort")) (vector->list levels))]
                          [known (map symbol->string (model-efforts known))]
                          [else '()])))])
      `(,@(if window `(("window" . ,window)) '())
        ,@(if max-output `(("max-output" . ,max-output)) '())
        ,@(if inputs `(("inputs" . ,inputs)) '())
        ,@(if (> (vector-length efforts) 0) `(("thinking" . "effort") ("efforts" . ,efforts)) '()))))

  (define (fetch-models! name token)
    "Asks which models the account NAME has, with TOKEN, and keeps them. Gives their names."
    (let-values ([(status body) (http-call "GET" (string-append (api-url) "/models")
                                  `(("authorization" . ,(string-append "Bearer " token))) #f)])
      (unless (and (= status 200) (vector? (%field body "models")))
        (errorf #f "the models of the ChatGPT account ~a were not given: status ~a" name status))
      (let* ([listed (filter (lambda (m) (and (%field m "slug") (equal? (%field m "visibility") "list")))
                       (vector->list (%field body "models")))]
             ;; A model is chosen as SLUG for the default account, or as SLUG@NAME.
             [entries (apply append
                        (map (lambda (m)
                               (let ([entry (%entry m)] [slug (%field m "slug")])
                                 (list (cons slug entry) (cons (string-append slug "@" name) entry))))
                          listed))]
             [temporary (string-append (%path name) ".new")])
        (call-with-output-file temporary
          (lambda (out) (put-string out (json->string `(("chatgpt" . ,entries)))))
          'replace)
        (rename-file temporary (%path name))
        (map (lambda (m) (%field m "slug")) listed))))

  (define %read (make-hashtable string-hash string=?))

  (define (load-catalogs!)
    "Has chez-ai know the models of every account, as they were last asked for."
    (for-each
      (lambda (name)
        (let ([path (%path name)])
          (when (file-exists? path)
            (let* ([modified (file-modification-time path)]
                   [time (cons (time-second modified) (time-nanosecond modified))])
              (unless (equal? (hashtable-ref %read name #f) time)
                (read-models! path)
                (hashtable-set! %read name time))))))
      (account-names))))
