
(define-generic/simple (head s))
(define-generic/simple (tail s))

(define-method (head (list? l))
  (car l))

(define-method (tail (list? l))
  (cdr l))

