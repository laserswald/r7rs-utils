
(define (rec . args)
  (apply alist->hash-table args (list (make-default-comparator))))

(define (rec-ref rec field-name)
  (hash-table-ref/default rec field-name #f))

(define (rec-adjoin rec field-name value)
  (hash-table-set! field-name value rec))

(define (rec-fields rec)
  (hash-table-keys rec))

(define (rec-for-each proc rec)
  (hash-table-for-each proc rec))
