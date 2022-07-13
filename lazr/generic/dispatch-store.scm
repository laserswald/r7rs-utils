;;;;
;;;; Define a dispatch store interface.
;;;;
;;;; Dispatch stores encapsulate the mechanics of storing and retrieving 
;;;; methods or sets of methods from a generic procedure.
;;;;

(define (dispatch-store-get-handler store args)
  ((store 'get-handler) args))

(define (dispatch-store-get-applicable-handlers store args)
  ((store 'get-handler) args))

(define (dispatch-store-add-handler! store applicability handler)
  ((store 'add-handler!) applicability handler))

(define (dispatch-store-default-handler store)
  ((store 'get-default-handler)))

(define (dispatch-store-set-default-handler! store handler)
  ((store 'set-default-handler!) handler))

(define (dispatch-store? obj)
  (and (procedure? obj)
       (obj 'get-handler)
       (obj 'add-handler!)
       (obj 'get-default-handler)
       (obj 'set-default-handler!)))

