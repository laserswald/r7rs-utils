(define-library (lazr check assert)
  (export
   assert
   assertion-error?
   assertion-error-expression
   assertion-error-message)

  (import (scheme base))

  (begin
    (define-record-type <assertion-error>
      (make-assertion-error expr message)
      assertion-error?
      (expr assertion-error-expression)
      (message assertion-error-message))

    (define (assertion-error expression . message)
      (raise-continuable
       (make-assertion-error expression message)))

    (define-syntax assert
      (syntax-rules ()
        ((assert expression message ...)
         (or expression
             (assertion-error expression message ...)))
        ((assume . _)
         (syntax-error "invalid assume syntax"))))))
