(define-library (lazr test)
  (export check-exception)
  (import (scheme base)
          (srfi 78))
  (begin
    (define-syntax check-exception
      (syntax-rules ()
        ((_ expression)
         (check-exception expression error-object?))
        ((_ expression exception-type?)
         (let ((exception #f))
           (guard (exn ((exception-type? exn)
                        (set! exception exn))
                       (else
                        (raise exn)))
             expression)
           (check (not (equal? exception #f)) => #t)))))))
