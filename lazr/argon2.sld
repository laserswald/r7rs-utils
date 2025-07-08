
(define password-pepper
  (or (string->utf8 (get-environment-variable "AUTH_PEPPER"))
      (error "auth: no defined environment variable 'AUTH_PEPPER'")))

;; argon2-hash (bytevector? bv) (bytevector? salt) -> bytevector?
(define (hash-password bv salt)
  ())
