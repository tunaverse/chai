#!chai
(plugin openai)
(import (chai) (models) (options) (only (ai) openai))

(options:define-option key '(variable "OPENAI_API_KEY") models:key?
  "Where the key comes from: (variable NAME), (file PATH) or (command LINE).")
(options:define-option url #f (lambda (v) (or (not v) (string? v))) "Another address of the API, such as a proxy's.")

(models:add-key-provider! "openai" openai key url)
