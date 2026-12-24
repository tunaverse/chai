(library (chai engine rpc)
  (export protocol-version program-version own-methods read-lines! result-line error-line notification-line request-line
    rpc-refuse rpc-refusal? rpc-refusal-code rpc-refusal-data
    parse-code invalid-request-code no-method-code invalid-params-code internal-code)
  (import (chezscheme) (json) (net) (chai engine json))

  (define protocol-version 1)
  (define program-version "0.1.0")

  ;; Those that the server answers itself, before it looks for a plugin's.
  (define own-methods
    '("hello" "stop" "list" "create" "defaults" "delete" "state" "tree" "watch-list" "unwatch-list" "agents" "modes" "plugins"
      "models" "history" "watch" "unwatch" "send" "take-back" "cancel" "continue" "answer" "settings" "compact" "reload" "move"
      "read-work" "message-work" "stop-work" "send-to-background" "import" "hide" "fork" "label" "offer-tools" "tool-result"
      "accounts" "sign-in" "answer-sign-in" "stop-sign-in" "sign-out"))

  (define parse-code -32700)
  (define invalid-request-code -32600)
  (define no-method-code -32601)
  (define invalid-params-code -32602)
  (define internal-code -32603)

  (define-condition-type &rpc-refusal &error make-rpc-refusal rpc-refusal?
    (code rpc-refusal-code) (data rpc-refusal-data))

  (define rpc-refuse
    (case-lambda
      [(code message) (rpc-refuse code message #f)]
      [(code message data)
       (raise (condition (make-rpc-refusal code data) (make-message-condition message)))]))

  (define (line . fields)
    (let* ([bytes (json->bytevector (apply object (field "jsonrpc" "2.0") fields))]
           [n (bytevector-length bytes)] [whole (make-bytevector (fx+ n 1) 10)])
      (bytevector-copy! bytes 0 whole 0 n)
      whole))
  (define (result-line id result) (line (field "id" id) (field "result" result)))
  (define (error-line id code message data)
    (line (field "id" id)
      (field "error" (object (field "code" code) (field "message" message) (optional "data" data)))))
  (define (notification-line method params) (line (field "method" method) (field "params" params)))
  (define (request-line id method params)
    (line (field "id" id) (field "method" method) (field "params" params)))

  (define (joined chunks size)
    (let ([whole (make-bytevector size)])
      (let loop ([rest chunks] [end size])
        (unless (null? rest)
          (let ([start (fx- end (bytevector-length (car rest)))])
            (bytevector-copy! (car rest) 0 whole start (bytevector-length (car rest)))
            (loop (cdr rest) start))))
      whole))

  (define (part bytes start end)
    (let ([b (make-bytevector (fx- end start))])
      (bytevector-copy! bytes start b 0 (fx- end start))
      b))

  (define (newline-after bytes start)
    (let ([n (bytevector-length bytes)])
      (let loop ([i start])
        (cond [(fx= i n) #f] [(fx= (bytevector-u8-ref bytes i) 10) i] [else (loop (fx+ i 1))]))))

  (define chunk-size 65536)

  ;; Gives USE! each line as bytes until the other side ends or USE! gives
  ;; #f. Gives #t for the end, and #f after a line longer than LONGEST, which
  ;; is not kept.
  (define (read-lines! socket longest use!)
    (let receive ([chunks '()] [size 0])
      (let ([bytes (socket-receive socket chunk-size)])
        (if (eof-object? bytes)
            #t
            (let loop ([start 0] [chunks chunks] [size size])
              (let* ([end (newline-after bytes start)]
                     [rest (part bytes start (or end (bytevector-length bytes)))]
                     [chunks (cons rest chunks)] [size (fx+ size (bytevector-length rest))])
                (cond
                  [(fx> size longest) #f]
                  [(not end) (receive chunks size)]
                  [(use! (joined chunks size)) (loop (fx+ end 1) '() 0)]
                  [else #t]))))))))
