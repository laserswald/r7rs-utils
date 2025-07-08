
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
(define-record-type <simple-storage>
  (simple-storage rules default)
  simple-storage?

  ;; The list of "rules" to dispatch upon.
  (rules simple-storage-rules simple-storage-set-rules!)

  ;; The default method.
  (default simple-storage-default))

;;;
;;; Create a simple storage instance.
;;;
(define (make-simple-storage default)
  (simple-storage '() default))

(define (simple-storage-add! storage applicability handler)
  (for-each (lambda (predicates)
	      (let ((p (assoc predicates (simple-storage-rules storage))))
		(if p
		    (set-cdr! p handler)
		    (simple-storage-set-rules! storage
					       (cons (cons applicability handler) rules)))))
	    applicability))

(define (simple-storage-select storage arguments)
  (let ((rule
	 (find (lambda (rule)
		 (predicates-match? (car rule) args))
	       (simple-storage-rules storage))))
    (and rule
	 (list (car rule)))))

(define simple-storage-dispatcher&
  (make-dispatcher simple-storage?
		   simple-storage-add!
		   simple-storage-select))
