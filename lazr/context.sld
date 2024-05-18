
(define-library (lazr context)
  (export context
          context?

          context-pure
          context-bind
          with-context) 

  (import (scheme base))

  (begin
    (define-record-type <context>
      (%context pure bind)
      context?
      (pure context-pure)
      (bind context-bind))

    (define (context-do ctx initial . transformations)
      (fold
       (lambda (val xform)
         ((context-bind ctx) val xform))
       ((context-pure ctx) initial)
       transformations))))
      

