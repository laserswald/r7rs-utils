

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

(define-record-type <simple-dispatcher>
  (make-simple-dispatcher rules default)
  simple-dispatcher?
  (rules simple-dispatcher-rules)
  (default simple-dispatcher-default))

(define (simple-dispatcher-add! rules args)
  (let ((rule
         (find (lambda (rule)
                 (predicates-match? (car rule) args))
               rules)))
    (and rule (cdr rule))))

(define (add-handler! rules applicability handler)
  (for-each (lambda (predicates)
              (let ((p (assoc predicates rules)))
                (if p
                  (set-cdr! p handler)
                  (set! rules
                        (cons (cons applicability handler)
                              rules)))))
            applicability))

(make-dispatcher add-handler! get-handler)

