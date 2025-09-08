
(define-library (lazr collection lists)
  (export superlative diminutive
          flatten)
  (import (scheme base)
          (srfi 1)
          (lazr combinator))
  
  (begin

    (define (flatten list-of-lists)
      (cond ((null? list-of-lists) '())
            ((pair? (car list-of-lists))
             (append (flatten (car list-of-lists))
                     (flatten (cdr list-of-lists))))
            (else (cons (car list-of-lists)
                        (flatten (cdr list-of-lists))))))

    (define (superlative >? xs)
     (fold (lambda (a b) 
             (if (>? a b) a b)) 
           xs))

    (define (diminutive >? xs)
      (superlative (complement >?) xs))))

  
