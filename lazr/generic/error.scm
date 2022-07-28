
(define-record-type <generic-procedure-error>
  (make-generic-procedure-error name message)
  generic-procedure-error?
  (name generic-procedure-error-name)
  (message generic-procedure-error-message))

(define-syntax generic-procedure-error
  (syntax-rules ()
    ((_ name message)
     (raise (make-generic-procedure-error name message)))))
