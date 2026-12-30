#!chai
(plugin ask)
(import (chai) (tools))

(define (%ask call)
  (tools:ask! call (tools:argument call "question") (vector->list (tools:argument call "choices" '#()))))

(tools:add! "ask" "Asks the user something, and gives his answer."
  '(("question" "string" "The question, with all he needs to answer it")
    ("choices" (("type" . "array") ("items" . (("type" . "string"))))
      "Answers he may pick from; he may write his own all the same" optional))
  %ask %ask #f)
