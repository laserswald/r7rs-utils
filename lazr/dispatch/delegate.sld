
(define-library (lazr delegate)
  (export
   make-forwarding-accessor
   make-forwarding-mutator
   make-forwarded-field
   make-updater

   make-set-delegates)

  (import (scheme base)
          (scheme set))
  
  (begin
   
   (define (make-forwarding-accessor wrapper-delegate delegate-value)
     (lambda (wrapper)
       (delegate-value (wrapper-delegate wrapper))))

   (define (make-forwarding-mutator wrapper-delegate delegate-set-value!)
     (lambda (wrapper value)
       (delegate-set-value! (wrapper-delegate wrapper) value)))

   (define (make-forwarded-field wrapper-delegate delegate-value delegate-set-value!)
     (values (make-forwarding-accessor wrapper-delegate delegate-value)
             (make-forwarding-mutator wrapper-delegate delegate-set-value!)))
   
   (define (make-updater wrapper-delegate delegate-value delegate-set-value!)
     (lambda (wrapper fn)
       (let ((delegate (wrapper-delegate wrapper)))
         (delegate-set-value! delegate (fn (delegate-value delegate))))))

   ;;;
   ;;; Create mutating procedures for a delegated set.
   ;;;
   (define (make-set-delegates base-accessor base-mutator)
     (define (adjoin base val)
       (base-mutator base (set-adjoin (base-accessor base) val)))

     (define (remove base val)
       (base-mutator base (set-delete (base-accessor base) val)))

     (define (contains? base val)
       (set-contains? (base-accessor base) val))

     (values adjoin remove contains?))))

