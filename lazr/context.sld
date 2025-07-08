
(define-library (lazr context)
  (export context
          context?

          context-pure
          context-bind
          with-context) 

  (import (scheme base)
          (lazr behavior))

  (begin
    (define-behavior-type <context>
      (context pure bind)
      context?
      (pure (context-pure ctx val) context-pure-proc)
      (bind (context-bind ctx cv proc) context-bind-proc))))

