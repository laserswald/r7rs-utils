
(define-syntax define-generic
  (syntax-rules (:dispatcher)
    ((_ (name . args))
     (define-generic (name args) #f))
    ((_ (name . args) default)
     (define-generic (name args) default :dispatcher (make-default-dispatcher)))
    ((_ (name . args) default :dispatcher dispatcher)
     (define name (make-generic 'name (length args) default dispatcher)))))

(define-syntax define-method
  (syntax-rules ()
    ((define-method (name (predicate arg) ...) body)
     (begin
       (unless (find-generic-procedure 'name)
         (define-generic/simple name arg ...))
       (generic-procedure-add-handler! name 
                                       (list predicate ...)
                                       (lambda (arg ...) body))))))

