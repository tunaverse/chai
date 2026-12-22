;;; dying-engine.sps SCENARIO FOLDER
(import (chezscheme) (chai engine) (support) (scenarios) (only (chai engine system) path-join))

(let ([name (cadr (command-line))] [folder (caddr (command-line))])
  (begin-scenario!
    (open-engine (path-join folder "data") (scenario-plugins folder kill-self!)) folder name))
