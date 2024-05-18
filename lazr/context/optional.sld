
(define-library (lazr context optional)
  (export some some? some-unwrap
          none none?
          optional?
          optional-ctx)

  (import (scheme base)
          (lazr context))

  (begin
    (define-record-type <some>
      (some value)
      some?
      (value some-unwrap))

    (define-record-type <none>
      (%none)
      none?)

    (define none (%none)) 

    (define (optional? value)
      (or (some? value) (none? value)))

    (define optional-ctx
      (context (lambda (value)
                 (some value))
               (lambda (cvalue procedure)
                 (if (some? cvalue)
                     (some (procedure (some-unwrap cvalue)))
                     none))))))
