
(define-library (lazr delegate)
  (export make-accessor-delegate
          make-mutator-delegate

          make-list-delegates

          make-vector-delegates

          make-set-delegates
          make-bag-delegates

          make-mapping-delegates
          make-hash-table-delegates)

  (import (scheme base))
  
  (begin
   
   (define (make-forwarding-accessor wrapper-delegate delegate-value)
     (lambda (wrapper)
       (delegate-value (wrapper-delegate wrapper))))

   (define (make-forwarding-mutator wrapper-delegate delegate-set-value!)
     (lambda (wrapper value)
       (delegate-set-value! (wrapper-delegate wrapper) value)))

   (define (make-forwarded-field! wrapper-delegate delegate-value delegate-set-value!)
     (values (make-accessor-delegate wrapper-delegate delegate-value)
             (make-mutator-delegate wrapper-delegate delegate-set-value!)))
   
   (define (make-updater! wrapper-delegate delegate-value delegate-set-value!)
     (lambda (wrapper fn)
       (let ((delegate (wrapper-delegate wrapper)))
         (delegate-set-value! delegate (fn (delegate-value delegate))))))

   ;;;
   ;;; Create mutating procedures for a delegated set.
   ;;;
   (define (make-set-delegates! base-accessor base-mutator)
     (define (adjoin base val)
       (base-mutator base (set-adjoin (base-accessor base) value)))

     (define (remove base val)
       (base-mutator base (set-delete (base-accessor base) value)))

     (define (contains? base value)
       (set-contains? (base-accessor base) value))

     (values adjoin! remove! contains?))))

