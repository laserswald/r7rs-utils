(define-library (lazr combinator)

  (export constantly 
          identity
          compliment
          curry
          compose
          rcompose)

  (import (scheme base) 
          (scheme read)
          (srfi 1))

  (begin
   
   (define (constantly x)
     (lambda args x))
   
   (define (identity x) x)

   (define (compliment fn)
     (lambda args (not (apply fn args))))

   (define (curry fn v) 
     (lambda (x) (fn v x)))
   
   (define (compose2 f g)
     (lambda args 
       (call-with-values (lambda () (apply f args))
                         f)))
   
   (define (compose . functions)
     (reduce compose2 values functions))
   
   (define (rcompose . functions)
     (apply compose (reverse functions)))))

