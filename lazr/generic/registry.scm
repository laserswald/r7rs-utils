
;;;
;;; A global table of generic procedures.
;;;

(define generic-registry? hash-table?)
(define (generic-registry-ref gr name) (hash-table-ref/default gr name #f)) 
(define (generic-registry-set gr name g) (hash-table-set! gr name g))

(define current-generic-procedures
  (make-parameter (make-hash-table (make-default-comparator))
                  generic-registry?))

(define (find-generic-procedure name)
  (generic-registry-ref (current-generic-registry) name))

(define (register-generic-procedure name procedure)
  (generic-registry-set! (current-generic-registry) name procedure))

