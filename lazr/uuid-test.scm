(import (scheme base)
        (scheme write)
        (lazr uuid)
        (srfi 78))

(check-reset!)

(define v1-uuid (parse-uuid "123e4567-e89b-12d3-a456-426614174000"))
(define v4-uuid (parse-uuid "23ff2a4d-fd1c-444f-993b-86328c4e7871"))
(define ms-uuid (parse-uuid "23ff2a4d-fd1c-444f-c93b-86328c4e7871"))

(check (uuid-version v1-uuid) => 1)
(check (uuid-version v4-uuid) => 4)
(check (uuid-version v4-uuid) => 4)

(check (uuid-variant v1-uuid) => 'rfc4122)
(check (uuid-variant v4-uuid) => 'rfc4122)
(check (uuid-variant ms-uuid) => 'microsoft)

(check (nil-uuid? nil-uuid) => #t)

(let ((random-uuid (uuid-v4)))
  (check (uuid-version random-uuid) => 4)
  (check (uuid-variant random-uuid) => 'rfc4122)
  (check (uuid=? random-uuid (parse-uuid (uuid->string random-uuid))) => #t))

(check-report)
