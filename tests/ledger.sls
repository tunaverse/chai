#!chai
(plugin ledger)
(import (chai) (tools))

(define (%write! path text)
  (call-with-port (open-file-output-port path (file-options no-fail no-truncate append) (buffer-mode block)
                    (native-transcoder))
    (lambda (out) (put-string out text))))

(define (%run call)
  (let ([path (tools:argument call "path")] [token (tools:argument call "token")])
    (%write! path (format "start ~a\n" token))
    (sleep (make-time 'time-duration 50000000 0))
    (%write! path (format "end ~a\n" token))
    (string-append "result-of-" token)))

(tools:add! "ledger" "Writes two lines to a file."
  '(("path" "string" "The file") ("token" "string" "What to write")) %run)
