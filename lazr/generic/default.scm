
(define (make-filtering-dispatch-store choose-handler)
  (lambda ()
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
      (lambda (message)
        (case message
         ((get-handler) get-handler)
         (else (delegate message)))))))
        

