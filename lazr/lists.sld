
(define-library (lazr lists)
  (export superlative diminutive)
  (import (scheme base)
          (scheme list))
  
  (begin

   (define (superlative >? xs)
    (fold (lambda (a b) 
            (if (>? a b) a b)) 
          xs))

   (define (diminutive >? xs)
    (superlative (complement >?) xs))))

  
