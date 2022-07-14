;;;
;;; lazr/metadata.sld
;;;
;;; Create and store metadata about values safely.
;;;

(define-library (lazr metadata)
  (export 
   make-metadata)

  (import 
   (scheme base)
   (scheme hash-table)
   (scheme comparator))
  
  (begin

   ;;;
   ;;; Create a metadata storage table with setter and getter.
   ;;;
   (define (make-metadata key-comparator value-recognizer)

     (unless (comparator? key-comparator)
             (error "Expected comparator:" key-comparator))

     (unless (procedure? value-recognizer)
             (error "Expected procedure:" value-recognizer))

     ;; Try to make a weak hash table if the implementation supports it
     (let ((store (make-hash-table key-comparator 'weak-values)))

       (define (set-metadata! obj meta)
         (unless (value-recognizer meta)
                 (error "Invalid metadata:" meta))
         (hash-table-set! store obj meta))

       (define (metadata-ref key)
         (hash-table-ref/default store key #f))

       (define (metadata-delete! key)
         (hash-table-ref/default store key #f))

       (values store set-metadata! metadata-ref metadata-delete!)))))

