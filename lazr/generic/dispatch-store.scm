;;;;
;;;; Define a dispatch store interface.
;;;;
;;;; Dispatch stores encapsulate the mechanics of storing and retrieving
;;;; sets of methods from a generic procedure.
;;;;

(define-record-type <dispatcher>
  (make-dispatcher recognizer     ; Recognize the methods that this dispatcher is
                                  ; built for.
                   add-method 
                   select-method)
  dispatcher?
  (recognizer     dispatcher-type-test-predicate)
  (add-method     dispatcher-add-impl)
  (select-method  dispatcher-select-impl))

(define (dispatcher-test-type dispatcher obj)
  ((dispatcher-type-test-predicate dispatcher) obj))

(define (dispatcher-check-type dispatcher obj)
  (if (dispatcher-instance? dispatcher storage)
      #t
      (error "Dispatcher behavior does not match instance:" dispatcher storage)))

(define (dispatcher-add! dispatcher storage method)
  (dispatcher-check-type dispatcher storage)
  ((dispatcher-add-impl dispatcher) storage method))

;; Select all methods that match the arguments.
(define (dispatcher-select dispatcher storage arguments)
  (dispatcher-check-type dispatcher storage)
  ((dispatcher-select-impl dispatcher) storage arguments))

;;
;; Dispatcher combinators
;;

;; Create a dispatcher that combines the returned methods using `combine-methods` when returning.
(define (make-combining-dispatcher base-dispatcher combine-methods)

  (define (select-combined-method dispatcher impl . arguments)
    (let* ((applicable-methods (dispatcher-select base impl arguments))
           (final-method       (combine-methods sorted-methods)))
      (list final-method)))

  (make-dispatcher (dispatcher-type-test-predicate base-dispatcher)
                   (dispatcher-add-impl base-dispatcher)
                   select-combined-method))

(define (first-method-combiner methods)
  (if (null? methods)
      (error "first-method-combiner: no methods!")
      (car methods)))
