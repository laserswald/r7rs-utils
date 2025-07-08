
(define-library (lazr check contract)
  (export define/contract)
  (import (scheme base))
  (begin

    (define-syntax define/contract
      (syntax-rules (->)
        ((define/contract (name . parameters)
           (-> param-contracts ... return-contract)
           body ...)
         (define name
           (lambda args
             (define inner 
               (lambda ()
                 body ...))
             (check-contract-arguments 'name args param-contracts)
             (contract-return return-contract (inner)))))))

    (define (check-contract-arguments name args contracts)
      (let loop ((args args)
                 (contracts contracts))
        (cond ((and (null? args) (null? contracts))
               #t)
              ((null? args)
               (error "Contract violation: not enough arguments for " name))
              ((null? contracts)
               (error "Contract violation: too many arguments for " name))
              (else 
               (let ((arg (car args))
                     (contract (cdr args)))
                 (if (not (contract arg))
                   (error "Contract violation: argument does not satisfy contract: " arg contract)
                   (loop (cdr args)
                         (cdr contracts))))))))

    (define (contract-return contract value)
      (if (contract value) value
        (error "Contract violation: Invalid return value: " value)))))
