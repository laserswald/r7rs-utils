(import (scheme base)
        (scheme load)
        (scheme write)
        (scheme show)
        (lazr check)
        (only (lazr test) check-exception))

(check-reset!)

(define-record-type/checks <street-address>
  (make-street-address number street)
  street-address?
  ((number number?) street-address-number street-address-number-set!)
  ((street string?) street-address-name))

(define street-addr (make-street-address 300 "Main Street"))

(check (number? (street-address-number street-addr)) => #t)
(check (string? (street-address-name street-addr)) => #t)

(check-exception
 (street-address-number-set! street-address "Not a number!"))

(check-exception
 (make-street-address "Not a number!" 12345))

(check-report)
