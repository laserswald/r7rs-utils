(import (scheme base))
(import (scheme load))
(import (srfi 78))

(check-reset!)
(load "lazr/uuid-test.scm")
(load "lazr/ip-address-test.scm")
(load "lazr/protocol-test.scm")
;; Following are dead, uncomment them when ready
; (load "lazr/check/define-checked-test.scm")
; (load "lazr/generic/test.scm")
(load "lazr/persistence-test.scm")
(check-report)
