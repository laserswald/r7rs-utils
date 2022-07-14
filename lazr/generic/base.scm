
(define-record-type <generic-procedure-error>
  (make-generic-procedure-error name message)
  generic-procedure-error?
  (name generic-procedure-error-name)
  (message generic-procedure-error-message))

(define-syntax generic-procedure-error
  (syntax-rules ()
    ((_ name message)
     (raise (make-generic-procedure-error name message)))))


(define *generic-procedures*
  (make-hash-table (make-default-comparator)))

(define (find-generic-procedure name)
  (hash-table-ref *generic-procedures* name))

(define (register-generic-procedure name procedure)
  (hash-table-set! *generic-procedures* name procedure))

;;;
;;; Generic procedures.
;;;

(define (generic-procedure-constructor dispatch-store-maker)
  (lambda (name arity default-handler)
    (let ((metadata
           (make-generic-metadata
             name arity (dispatch-store-maker)
             (or default-handler
                 (error-generic-procedure-handler name)))))
      (define (the-generic-procedure . args)
        (generic-procedure-dispatch metadata args))
      (set-generic-procedure-metadata! the-generic-procedure metadata)
      (register-generic-procedure name the-generic-procedure)
      the-generic-procedure)))

(define (error-generic-procedure-handler name)
  (lambda args
    (error "Generic procedure error: no such method for arguments in" name)))

(define (generic-procedure-dispatch metadata args)
  (let ((handler
         (generic-metadata-get-handler metadata args)))
    (apply handler args)))

(define (generic-procedure-add-handler! generic-procedure applicability handler)
  (let ((store (generic-metadata-dispatch-store
                (generic-procedure-metadata generic-procedure))))
    (dispatch-store-add-handler! store applicability handler)
    generic-procedure))

(define-syntax define-generic
  (syntax-rules (:dispatcher)
    ((_ (name . args))
     (define-generic (name args) #f))
    ((_ (name . args) default)
     (define-generic (name args) default :dispatcher (make-default-dispatcher)))
    ((_ (name . args) default :dispatcher dispatcher)
     (define name (make-generic 'name (length args) default dispatcher)))))

(define-syntax define-method
  (syntax-rules ()
    ((define-method (name (predicate arg) ...) body)
     (begin
       (unless (find-generic-procedure 'name)
         (define-generic/simple name arg ...))
       (generic-procedure-add-handler! name 
                                       (list predicate ...)
                                       (lambda (arg ...) body))))))

