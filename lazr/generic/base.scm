(define *generic-procedures*
  (make-hash-table (make-default-comparator)))

(define (find-generic-procedure name)
  (hash-table-ref *generic-procedures* name))

(define (register-generic-procedure name procedure)
  (hash-table-set! *generic-procedures* name procedure))

;;;
;;; Generic procedures.
;;;

(define (make-generic name arity default-handler dispatcher)
  (let ((metadata (make-generic-metadata
                    name arity dispatcher
                    (or default-handler
                        (error-generic-procedure-handler name)))))

    (define (the-generic-procedure . args)
      (dispatcher-apply (generic-metadata-dispatcher metadata) args))

    (set-generic-procedure-metadata! the-generic-procedure metadata)

    (register-generic-procedure name the-generic-procedure)

    the-generic-procedure))

(define (error-generic-procedure-handler name)
  (lambda args
    (error "Generic procedure error: no such method for arguments in" name)))

(define (generic-procedure-dispatch metadata args)
  (let ((handler
         (generic-metadata-get-handler metadata args)))
    (apply handler args)))

(define (generic-procedure-add-handler! generic-procedure applicability handler)
  (let ((store (generic-metadata-dispatcher
                (generic-procedure-metadata generic-procedure))))
    (dispatcher-add-handler! store applicability handler)
    generic-procedure))

