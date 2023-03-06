
(define-syntax define-generic
  (syntax-rules (:dispatcher)
    ((_ (name . args))
     (define-generic (name args) #f))
    ((_ (name . args) default)
     (define-generic (name args) default :dispatcher (make-default-dispatcher)))
    ((_ (name . args) default :dispatcher dispatcher)
     (define name (make-generic 'name (length args) default dispatcher)))))

(define-syntax define-method
  (syntax-rules (=>)
    ;; Implicit type-based applicability
    ((define-method (name (predicate arg) ...) body)
     (begin
       (unless (find-generic-procedure 'name)
         (define-generic/simple name arg ...))
       (generic-procedure-add-handler! name 
                                       (list 'and predicate ...)
                                       (lambda (arg ...) body))))

    ;; Explicit applicability expression
    ((define-method (name . args) applicability => body)
     (begin
       (unless (find-generic-procedure 'name)
         (define-generic/simple name . args))
       (generic-procedure-add-handler! name 
                                       applicability 
                                       (lambda (args) body))))))
