(import (lazr ip-address))

(check-reset!)

(check (ip-address? ipv4-broadcast) => #t)
(check (ipv4-address? ipv4-broadcast) => #t)

(check-report)
