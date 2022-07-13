
(import (scheme base)
        (scheme write)
        (lazr generic))

(define-generic/simple (head s))
(define-generic/simple (tail s))

(define-method/simple (head (list? l))
  (car l))

(define-method/simple (tail (list? l))
  (cdr l))

(display (head '(a b c)))
(newline)

(display (tail '(a b c)))
(newline)

