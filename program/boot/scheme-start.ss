(import (chezscheme) (only (chez-agent main) main))

;; A boot file loads before Chez has finished starting, so it must not run the
;; program itself; Chez calls scheme-start once it has.
(suppress-greeting #t)
(scheme-start main)
