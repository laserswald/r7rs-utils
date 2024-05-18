
(define-library (lazr context nonderterminate)

  (export nondeterminate-ctx)

  (import (scheme base)
          (scheme list)
          (lazr context))

  (begin

   (define nondeterminate-ctx
     (letrec ((pure list)
              (bind
               (lambda (cv proc)
                 (append-map proc cv)))) 
       (context pure bind))))) 
