
(define database '())

(define (fact predicate subject object valid?)
  (vector 'fact predicate subject object valid?))

(define (fact-predicate fact) (vector-ref fact 0))
(define (fact-subject fact) (vector-ref fact 1))
(define (fact-object fact) (vector-ref fact 2))
(define (fact-valid fact) (vector-ref fact 3))

(define (insert-fact! predicate subject object)
  (set! database
        (cons (fact predicate subject object #t)
              database)))

(define (insert-bidirectional-fact! predicate a b)
  (insert-fact! predicate a b)
  (insert-fact! predicate b a))

(define (lookup-facts predicate subject)
  (filter (lambda (fact)
            (and (equal? (fact-predicate fact) predicate)
                 (equal? (fact-subject fact) subject)))
          database))

(define (write-database filename)
  (with-output-to-file filename
    (lambda ()
      (write database))))

(define (match-pattern pattern data frame success failure)
  (cond ((equal? pattern data) (success frame)) 
        ((pattern-variable? pattern)
         ())
        (else (failure))))
