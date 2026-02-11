(define-library (lazr debug)
  (export
   debugging-enabled?
   debug-show
   with-debugging-enabled)

  (import (scheme base)
          (scheme write)
          (scheme show))
  (begin

    ;; Enable or disable debug printing
    (define debugging-enabled?
      (make-parameter #f
        (lambda (value)
          (if (boolean? value)
              value
              (error "debugging-enabled? must be a boolean but got " value)))))

    ;; Display the formatters only when this code has debugging turned on.
    (define (debug-show . formatters)
      (when (debugging-enabled?)
        (apply show (current-error-port) vals)))

    ;; Enable debugging for the next expression and all sub-expressions.
    (define-syntax with-debugging-enabled
      (syntax-rules ()
        ((_ body1 body ...)
         (parameterize ((debugging-enabled? #t))
           body1 body ...))))))
