
(import (scheme base)
        (scheme list))

(define-syntax define/contract
  (syntax-rules (->)
    ((define/contract (name . parameters)
       (-> param-contracts ... return-contract)
       body ...)
     (define name
       (lambda args
         (define inner 
           (lambda parameters
             body ...))
         (check-contract-arguments 'name args (list param-contracts ...))
         (contract-return return-contract (apply inner args)))))))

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
                 (contract (car contracts)))
             (if (not (contract-check contract arg))
               (error "Contract violation: argument does not satisfy contract: " arg contract)
               (loop (cdr args)
                     (cdr contracts))))))))

(define (contract-check contract value)
  (cond ((procedure? contract)
         (contract value))
        ((or (symbol? contract)
             (char? contract)
             (number? contract)
             (boolean? contract)
             (null? contract))
         (eqv? contract value))
        (else
         (error "Invalid contract:" contract))))

(define (contract-return contract value)
  (if (contract-check contract value) value
    (error "Contract violation: Invalid return value: " value)))

(define (or? . contracts)
  (lambda (x)
    (any (lambda (contract)
           (contract-check contract x))
         contracts)))
