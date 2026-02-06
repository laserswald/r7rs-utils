(import (scheme base)
        (srfi 78)
        (lazr test)
        (lazr combinator))

;;; constantly

;; Single value
(define five (constantly 5))
(check (five) => 5)
(check (five 1 2 3) => 5)
(check (five 'a 'b 'c 'd) => 5)


;; Multiple values
(define abc (constantly 'a 'b 'c))

(check-values (abc) => 'a 'b 'c)
(check-values (abc 123) => 'a 'b 'c)


(define non-positive? (complement positive?))
(check (non-positive? -1) => #t)
(check (non-positive? 0) => #t)
(check (non-positive? 1) => #f)

;; Odd renamed (to ensure we aren't accidentally checking the built-in odd?)
(define odd?* (complement even?))
(check (odd?* 0) => #f)
(check (odd?* 1) => #t)

;; Test curry
(define (add x y) (+ x y))
(define add-five (curry add 5))
(check (add-five 3) => 8)
(check (add-five 10) => 15)

;; Test compose and compose-right
(define (incr x) (+ x 1))
(define (double x) (* x 2))

;; Compose with no procedures degrades to 'values'
(check ((compose) 4) => 4)

;; Test compose with a single procedure
(check ((compose incr) 4) => 5)

;; Test compose with multiple procedures
(check ((compose double incr) 3) => 7) ; (double 3) => 6, (incr 6) => 7
(check ((compose incr double) 3) => 8) ; (incr 3) => 4, (double 4) => 8

;; Test compose-right
(check ((compose-right double incr) 3) => 8)  ; (incr 3) => 4, (double 4) => 8
(check ((compose-right incr double) 3) => 7) ; (double 3) => 6, (incr 6) => 7
