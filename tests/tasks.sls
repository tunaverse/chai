#!chai
(plugin tasks)
(import (chai) (tools))

(define (%tasks call)
  (format "~{~s~%~}" (map (lambda (t) (list (task-owner t) (task-state t) (task-frames t))) (live-tasks))))

(tools:add! "tasks" "Tells what runs." '() %tasks)
