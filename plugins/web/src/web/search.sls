(library (web search)
  (export search-exa search-searxng)
  (import (chezscheme) (libcurl) (json) (url))

  (define (field object name)
    (let ([found (and (pair? object) (assoc name object))]) (and found (cdr found))))

  (define (starts? text start)
    (let ([n (string-length start)]) (and (>= (string-length text) n) (string=? (substring text 0 n) start))))

  (define (options canceller)
    (http-options [max-redirects 0] [connect-timeout 15000] [timeout 60000] [canceller canceller]))

  (define (lines text)
    (let ([in (open-input-string text)])
      (let loop ([found '()])
        (let ([line (get-line in)])
          (if (eof-object? line) (reverse found) (loop (cons line found)))))))

  ;;; Exa, as its MCP server answers, with a key or without

  (define (limit!)
    (errorf #f "Exa refused the search for its limit on searches without a key, or that of the key. A key from \
                https://dashboard.exa.ai/api-keys, named by the option web:exa-key, has a limit of its own"))

  ;; The answer is a JSON object, alone or as the data of an event.
  (define (rpc-result body)
    (define (object text)
      (guard (c [(json-error? c) #f])
        (let ([found (string->json text)]) (and (or (field found "result") (field found "error")) found))))
    (define (event line) (and (starts? line "data:") (object (substring line 5 (string-length line)))))
    (let ([found (or (exists event (lines body)) (object body))])
      (unless found (errorf #f "Exa's answer could not be read"))
      (when (field found "error")
        (errorf #f "Exa: ~a" (or (field (field found "error") "message") "an error")))
      (field found "result")))

  ;; (title url passage) of each block, which begins with Title:, has URL: and ends with its passages under Highlights:
  ;; or Text:.
  (define (results text)
    (define (after line start)
      (and (starts? line start)
           (let loop ([i (string-length start)])
             (if (and (< i (string-length line)) (char-whitespace? (string-ref line i)))
                 (loop (+ i 1))
                 (substring line i (string-length line))))))
    ;; FOUND is the latest first.
    (define (joined found)
      (let ([kept (reverse (remp (lambda (line) (string=? line "")) found))])
        (if (null? kept)
            ""
            (fold-left (lambda (text line) (string-append text " " line)) (car kept) (cdr kept)))))
    (let loop ([lines (lines text)] [title #f] [url #f] [passage '()] [in? #f] [made '()])
      (define (with) (if url (cons (list title url (joined passage)) made) made))
      (cond
        [(null? lines) (reverse (with))]
        [(after (car lines) "Title:") => (lambda (t) (loop (cdr lines) t #f '() #f (with)))]
        [(and (not in?) (after (car lines) "URL:")) => (lambda (u) (loop (cdr lines) title u passage #f made))]
        [(and (not in?) (or (after (car lines) "Highlights:") (after (car lines) "Text:")))
         => (lambda (first) (loop (cdr lines) title url (list first) #t made))]
        [in? (loop (cdr lines) title url (if (member (car lines) '("---" "...")) passage (cons (car lines) passage))
               #t made)]
        [else (loop (cdr lines) title url passage #f made)])))

  (define (search-exa client url key query count canceller)
    "The results of Exa's MCP server at URL for QUERY, at most COUNT of them: lists of title, address and passage.
KEY is a key, or #f."
    (let* ([response
             (http-request client "POST" url
               (cons* '("Content-Type" . "application/json") '("Accept" . "application/json, text/event-stream")
                 (if key (list (cons "x-api-key" key)) '()))
               (json->bytevector
                 `(("jsonrpc" . "2.0") ("id" . 1) ("method" . "tools/call")
                   ("params" ("name" . "web_search_exa")
                             ("arguments" ("query" . ,query) ("numResults" . ,count)))))
               (options canceller))]
           [status (http-response-status response)])
      (cond
        [(= status 429) (limit!)]
        [(not (= status 200)) (errorf #f "Exa answered ~a" status)])
      (let* ([result (rpc-result (utf8->string (http-response-body response)))]
             [content (field result "content")]
             [text (if (vector? content)
                       (apply string-append
                         (map (lambda (part) (or (field part "text") "")) (vector->list content)))
                       "")])
        ;; The limit without a key comes as a status of 200 and this mark.
        (when (eq? (field (field result "_meta") "ai.exa/rateLimited") #t) (limit!))
        (when (eq? (field result "isError") #t) (errorf #f "Exa: ~a" text))
        (results text))))

  ;;; SearXNG, one's own metasearch server

  (define (search-searxng client url query count canceller)
    "The results of the SearXNG server at URL for QUERY, at most COUNT of them, as search-exa gives them."
    (let* ([asked (string-append url "/search?"
                    (alist->form-urlencoded `(("q" . ,query) ("format" . "json"))))]
           [response (http-request client "GET" asked '() #f (options canceller))])
      (unless (= (http-response-status response) 200)
        (errorf #f "the SearXNG server answered ~a; it has to allow the format json"
          (http-response-status response)))
      (let ([found (field (string->json (utf8->string (http-response-body response))) "results")])
        (unless (vector? found) (errorf #f "the SearXNG server's answer has no results"))
        (let ([all (map (lambda (r) (list (or (field r "title") "") (field r "url") (or (field r "content") "")))
                     (filter (lambda (r) (string? (field r "url"))) (vector->list found)))])
          (list-head all (min count (length all))))))))
