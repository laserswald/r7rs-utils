(import (scheme base)
        (scheme load)
        (scheme write)
        (scheme show))

(load "define-checked.scm")


(define-record-type/checks <street-address>
  (make-street-address number street)
  street-address?
  ((number number?) street-address-number set-street-address-number!)
  ((street string?) street-address-name))
