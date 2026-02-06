;;;; lazr combinator - procedure combinators
(define-library (lazr combinator)
  (export constantly complement 
          curry compose compose-right)

  (import (scheme base) (scheme read) (srfi 1))

  (begin
   ;;; Return a procedure that always returns `xs` as values.
   ;;;
   ;;; Useful for a base case when composing procedures.
   (define (constantly . xs)
     (lambda _ (apply values xs)))
   
   ;;; Return a predicate that is the logical complement of the given predicate.
   (define (complement p)
     (lambda args (not (apply p args))))

   ;;; Return a procedure that does the same thing as `f` but with the first
   ;;; arguments pre-filled.
   (define (curry f . xs)
     (lambda args 
       (apply f (append xs args))))
  
   ;;; Compose a number of procedures together. Each procedure's return
   ;;; values are passed as arguments to the next procedure.
   ;;;
   ;;; Procedures are composed from left to right: 
   ;;; 
   ;;;     (compose f g) => (g (f x))
   ;;;
   ;;; This is useful for pipelining data, but is not the standard 
   ;;; ordering of the mathematical compose operator (f ∘ g) => (f (g x))
   ;;;
   ;;; The composed procedure is not guaranteed to be freshly allocated.
   (define (compose . fs)

     ;; Compose two procedures.
     (define (compose2 f g)
       (lambda args 
         (call-with-values 
          (lambda () (apply g args)) 
          f)))

     (cond
      ((null? fs) values)

      ;; Small optimization: don't construct a new procedure if there is
      ;; only one argument.
      ((null? (cdr fs)) (car fs))

      (else (fold compose2 values fs))))

   ;;; Compose a number of functions together in the same way as `compose`, 
   ;;; but functions are applied right-to-left.
   (define (compose-right . functions)
     (apply compose (reverse functions)))))
