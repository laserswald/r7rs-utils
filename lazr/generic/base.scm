;;;; generic/base.scm

;;; make-unmatched-method (any? name) -> procedure?
;;;
;;; Create a method for the generic function NAME that will throw an error, explaining
;;; that the current arguments have no matching methods.
(define (make-unmatched-method name)
  (lambda args
    (error "Generic procedure error: no such method for arguments in" name)))


;;; make-generic (symbol? name) (positive? arity) (procedure? default-handler) (dispatcher? dispatcher) -> generic?
;;;
;;; Make a generic procedure with a name, arity, default handler and dispatch implementation.
;;;
;;; I
(define (make-generic name arity default-handler dispatcher)
  (let ((metadata (make-generic-metadata
                    name arity dispatcher
                    (or default-handler
                        (make-unmatched-method name)))))
    (define (the-generic-procedure . args)
      (dispatcher-apply (generic-metadata-dispatcher metadata) args))
    (set-generic-procedure-metadata! the-generic-procedure metadata)
    (register-generic-procedure name the-generic-procedure)
    the-generic-procedure))


;;; generic-procedure-add-handler! 
;;; 
;;;
(define (generic-procedure-add-handler! generic-procedure applicability handler)
  (let ((store (generic-metadata-dispatcher
                (generic-procedure-metadata generic-procedure))))
    (dispatcher-add-handler! store applicability handler)
    generic-procedure))


;;;
;;; 
;;;
(define (generic-procedure-dispatch metadata args)
  (let ((handler
         (generic-metadata-get-handler metadata args)))
    (apply handler args)))

