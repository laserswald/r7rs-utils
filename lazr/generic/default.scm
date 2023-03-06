
(define (make-filtering-dispatcher base-dispatcher)
                                       
  (let ((delegate (make-simple-dispatch-store)))
    (define (get-handler args)
      (let ((matching 
             (filter (lambda (rule)
                       (is-generic-handler-applicable? rule args))
                     ((dispatch-store-get-rules delegate)))))
        (cond ((null? matching)
               (dispatch-store-default-handler delegate))
              (else 
               (choose-handler 
                (map cdr (sort matching rule<))
                (dispatch-store-default-handler delegate))))))

    (make-dispatcher ()
                     (dispatcher-add-method-impl delegate)
                     get-handler)))

(define (make-flat-method-storage)
  (let ((storage '()))

    (define (add-method! applicability handler)
      (for-each (lambda (predicates)
                  (let ((p (assoc predicates storage)))
                    (if p
                      (set-cdr! p handler)
                      (set! storage
                            (cons (cons applicability handler)
                                  storage)))))
                applicability))

    (make-dispatcher list? add-method! select-method)))

(define (combine-methods/next methods)
  (let loop ((methods))
    (if (null? methods)
      (error 'no-more-methods))
    (let ((current-method (car methods))
          (next-method (loop cdr)))
      (lambda args
        (apply current-method ())))))

(define (make-dispatcher/next inner-dispatcher)
  (make-dispatcher (dispatcher-add-method-impl         inner-dispatcher)
                   (dispatcher-applicable-methods-impl inner-dispatcher)
                   (dispatcher-sort-methods            inner-dispatcher)
                   combine-methods/next))

(define (make-default-dispatcher)
  (make-dispatcher
   combine-methods/next))
   
