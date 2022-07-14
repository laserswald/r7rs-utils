;;;;
;;;; Define a dispatch store interface.
;;;;
;;;; Dispatch stores encapsulate the mechanics of storing and retrieving 
;;;; methods or sets of methods from a generic procedure.
;;;;

(define-record-type <dispatcher>
  (make-dispatcher all-handlers-proc
                   applicable-handlers-proc
                   add-handler-proc
                   default-handler-proc
                   set-default-handler-proc)
  dispatcher?
  (all-handlers-proc         dispatcher-all-handlers-proc)
  (applicable-handlers-proc  dispatcher-applicable-handlers-proc)
  (add-handler-proc          dispatcher-add-handler-proc)
  (default-handler-proc      dispatcher-default-handler-proc)
  (set-default-handler-proc  dispatcher-set-default-handler-proc))

(define (dispatch-store-get-handler store args)
  ((store 'get-handler) args))

(define (dispatch-store-get-applicable-handlers store args)
  ((store 'get-handler) args))

(define (dispatch-store-get-applicable-handlers store args)
  ((store 'get-handler) args))

(define (dispatch-store-add-handler! store applicability handler)
  ((store 'add-handler!) applicability handler))

(define (dispatch-store-default-handler store)
  ((store 'get-default-handler)))

(define (dispatch-store-set-default-handler! store handler)
  ((store 'set-default-handler!) handler))

