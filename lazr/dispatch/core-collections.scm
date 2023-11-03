
(define-syntax define-role
  (syntax-rules ()
    ((define-role name method more-methods ...)
     (begin
      (define-generic name (current-hierarchy) (lambda (x) #f))
      (define-generic method (current-hierarchy)) ...))))

(define-syntax define-fulfillment
  (syntax-rules ()
    ((define-fulfillment role specifier? 
       ((method . specifiers) impl) ...)
     (begin 
      (define-method (role (specifier? obj)) #t)
      (generic-add-method! method ())))))

(define-role sequence?
  (empty? first rest))

;;; ->

;;; Sequence interface.
(begin
 (define-generic sequence? (lambda (obj) #f))
 (define-generic empty?)
 (define-generic first)
 (define-generic rest))


(define-fulfillment sequence? list?
  ((empty? list?) null?)
  ((first list?) car)
  ((rest list?) cdr))

(generic-add-method! empty? (list list?) null?)
(generic-add-method! first (list list?) car)
(generic-add-method! rest (list list?) cdr)
(generic-add-method! sequence? (list list?) (lambda (s) #t))
(derive! list? sequence?)

(define-interface sizeable?
  ((size obj)))

(derive! sizeable? object?)

(define-implementation sizeable? list?
  ((size length)))

(define-implementation sizeable? vector?
  ((size vector-length)))

(define-implementation sizeable? string?
  ((size string-length)))

(define-implementation sizeable? bytevector?
  ((size bytevector-length)))


(define-implementation sequence? stream?
  ((empty? stream-null?)
   (first stream-car)
   (rest stream-cdr)))

(define-implementation sizeable? sequence?
  ((size (lambda (seq)
           (let loop ((current-size 0)
                      (seq seq))
             (if (empty? seq)
               current-size
               (loop (+ 1 current-size) 
                     (rest seq))))))))

(define-role traversable?
  ((traverse)))

(define-implementation traversable? sequence?
  (traverse (lambda (f seq)
              (unless (empty? seq)
                (f (first seq))
                (seq-for-each (rest seq))))))

(define (seq-find pred seq)
  (if (pred (first seq))
    (first seq)
    (seq-find pred (rest seq))))
