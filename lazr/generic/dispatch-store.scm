;;;;
;;;; Define a dispatch store interface.
;;;;
;;;; Dispatch stores encapsulate the mechanics of storing and retrieving
;;;; sets of methods from a generic procedure.
;;;;

;;; A protocol for managing the collection of methods of a generic procedure, including
;;; adding methods and retrieving the correct method to execute for a given call.
;;;
;;; The storage system that the dispatcher expects to operate on should be specified
;;; upon creation using the `recognizer` procedure, which should be a predicate that
;;; recognizes the data structure.
(define-record-type <dispatcher>
  (make-dispatcher recognizer     ; Recognize the methods that this dispatcher is
                                  ; built for.
                   add-method 
                   select-method)
  dispatcher?

  ;; Predicate for if this dispatcher works on the given value
  (recognizer     dispatcher-type-test-predicate)

  ;; Procedure to add a new method to the dispatcher.
  (add-method     dispatcher-add-impl)

  ;; select-method (storage? s) ((list-of any?) arguments) -> (list-of method?)
  ;;
  ;; Selects the matching methods from the dispatcher's storage. 
  (select-method  dispatcher-select-impl))


;;; Does the `dispatcher` operate on `obj`?
(define (dispatcher-test-type dispatcher obj)
  ((dispatcher-type-test-predicate dispatcher) obj))


;;; Throw an error if the `dispatcher` does not operate on `obj`.
(define (dispatcher-check-type dispatcher obj)
  (if (dispatcher-instance? dispatcher storage)
      #t
      (error "Dispatcher behavior does not match instance:" dispatcher storage)))


;;; Add the `method` to the `storage` with the dispatcher behavior.
(define (dispatcher-add! dispatcher storage method)
  (dispatcher-check-type dispatcher storage)
  ((dispatcher-add-impl dispatcher) storage method))


;; Select all methods that match the `arguments`.
(define (dispatcher-select dispatcher storage arguments)
  (dispatcher-check-type dispatcher storage)
  ((dispatcher-select-impl dispatcher) storage arguments))

;;
;; Dispatcher combinators
;;

;; Create a dispatcher that combines the returned methods using `combine-methods` when returning.
;;
;; `combine-methods` should take a list of methods and return a single method.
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
