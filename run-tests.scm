(import (scheme base))
(import (scheme load))
(import (srfi 78))

(check-reset!)
(load "lazr/uuid-test.scm")
(load "lazr/ip-address-test.scm")
(load "lazr/define-checked-test.scm")
(check-report)
