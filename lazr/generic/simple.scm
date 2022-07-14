(define (predicates-match? applicability args)
  (cond ((and (null? applicability) (null? args))
         #t)
        ((or (null? applicability) (null? args))
         #f)
        (else (and ((car applicability) (car args))
                   (predicates-match? (cdr applicability)
                                      (cdr args))))))
                                      
;;;
;;; Define a new simple dispatch store.
;;;
(define (make-simple-dispatch-store)
  (let ((rules '())
        (default-handler #f))

    (define (get-rules) 
      rules)

    (define (get-handler args)
      (let ((rule
             (find (lambda (rule)
                     (predicates-match? (car rule) args))
                   rules)))
        (and rule (cdr rule))))

    (define (add-handler! applicability handler)
      (for-each (lambda (predicates)
                  (let ((p (assoc predicates rules)))
                    (if p
                      (set-cdr! p handler)
                      (set! rules
                            (cons (cons applicability handler)
                                  rules)))))
                applicability))

    (define (get-default-handler) 
      default-handler)

    (define (set-default-handler! handler)
      (set! default-handler handler))
    
    (make-dispatcher all-handlers
                     applicable-handlers
                     add-handler!
                     get-default-handler
                     set-default-handler!)))

;; name arity default-handler
(define make-generic/simple
  (generic-procedure-constructor make-simple-dispatch-store))

