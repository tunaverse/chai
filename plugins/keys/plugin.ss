(import (chai places))
(define (no-model-chosen session)
  (and (not (and (session-setting session 'provider) (session-setting session 'model)))
       (deny
         (format "No ~a is chosen. Choose one in ~a/init.ss, such as with (set-default-settings! '((provider . \"anthropic\") (model . \"claude-opus-5-6\"))), and then chai restart."
           (if (session-setting session 'provider) "model" "provider") (settings-folder)))))
(register-provider! "anthropic" (anthropic (key-from-variable "ANTHROPIC_API_KEY")))
(register-provider! "openai" (openai (key-from-variable "OPENAI_API_KEY")))
(register-hook! 'request "provider" no-model-chosen)
