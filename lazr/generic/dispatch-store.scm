;;;;
;;;; Define a dispatch store interface.
;;;;
;;;; Dispatch stores encapsulate the mechanics of storing and retrieving 
;;;; methods or sets of methods from a generic procedure.
;;;;

(define-record-type <dispatcher>
  (make-dispatcher add-method
                   applicable-methods
                   sort-methods
                   combine-methods)
  dispatcher?
  (add-method         dispatcher-add-method-impl)
  (applicable-methods dispatcher-applicable-methods-impl)
  (sort-methods       dispatcher-sort-methods-impl)
  (combine-methods    dispatcher-combine-methods-impl))

(define (dispatcher-add-method! dispatcher method)
  ((dispatcher-add-method-impl dispatcher) method))

(define (dispatcher-applicable-methods dispatcher arguments)
  ((dispatcher-applicable-methods-impl dispatcher) arguments))

(define (dispatcher-sort-methods dispatcher methods)
  ((dispatcher-sort-methods-impl dispatcher) methods))

(define (dispatcher-combine-methods dispatcher methods)
  ((dispatcher-combine-methods dispatcher) method))

(define (dispatcher-apply dispatcher . arguments)
  (let* ((applicable-methods (dispatcher-applicable-methods dispatcher arguments))
         (sorted-methods     (dispatcher-sort-methods dispatcher applicable-methods))
         (final-method       (dispatcher-combine-methods dispatcher sorted-methods)))
    (apply final-method arguments)))

