;; Record for recording metadata for a generic procedure
(define-record-type <generic-metadata>
  (make-generic-metadata name arity dispatcher default-handler)
  generic-metadata?
  (name generic-metadata-name)
  (arity generic-metadata-arity)
  (dispatcher generic-metadata-dispatcher)
  (default-handler generic-metadata-default-handler))

(define-values
  (*generic-metadata* 
   set-generic-procedure-metadata! 
   generic-procedure-metadata
   delete-generic-procedure-metadata!)
  (make-metadata (make-default-comparator) generic-metadata?))

(define (generic-metadata-get-handler metadata args)
  (unless (generic-metadata? metadata)
    (error "Expected generic-metadata" metadata))
  (or (dispatch-store-get-handler
        (generic-metadata-dispatch-store metadata)
        args)
      (generic-metadata-default-handler metadata)))
