;;; dying-agent.sps SCENARIO FOLDER
(import (chezscheme) (agent) (support) (scenarios) (only (agent system) path-join))

(let ([name (cadr (command-line))] [folder (caddr (command-line))])
  (begin-scenario!
    (open-agent (path-join folder "data") (scenario-plugins folder kill-self!)) folder name))
