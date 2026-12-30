#!chai
(plugin anthropic)
(import (chai) (models) (options) (only (ai) anthropic))

(options:define-option key '(variable "ANTHROPIC_API_KEY") models:key?
  "Where the key comes from: (variable NAME), (file PATH) or (command LINE).")
(options:define-option url #f (lambda (v) (or (not v) (string? v))) "Another address of the API, such as a proxy's.")

(models:add-key-provider! "anthropic" anthropic key url)
