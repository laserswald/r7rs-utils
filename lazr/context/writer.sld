
(define-library (lazr context writer)

  (export make-written written? written-value written-log
          writer-ctx)

  (import (scheme base)
          (lazr context))

  (begin
    (define-record-type <writer>
      (%make-written value log)
      written?
      (value written-value)
      (log written-log))

    (define (make-written value log)
      (unless (list? log)
        (error "make-written: log is not a list" log))
      (%make-written value log))

    (define (writer-pure value)
      (make-written value '()))

    (define (writer-bind written procedure) 
      (let ((result (procedure (written-value context))))
        (make-written
         (written-value result)
         (append (written-log result)
                 (written-log context-value)))))

    (define writer-ctx
      (context writer-pure
               writer-bind))))
