;;;;
;;;;
;;;;
(define-record-type <method>
  (make-method applicability handler)
  method?
  (applicability method-applicability)
  (handler method-handler))

(define (applicability-applies? applicability args)
  (cond ((and (null? applicability) (null? args))
         #t)
        ((or (null? applicability) (null? args))
         #f)
        (else (and ((car applicability) (car args))
                   (applicability-applies? (cdr applicability) (cdr args))))))


