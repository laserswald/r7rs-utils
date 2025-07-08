
(define months '((january   . 31)
                 (february  . 28)
                 (march     . 31)
                 (april     . 30)
                 (may       . 31)
                 (june      . 30)
                 (july      . 30)
                 (august    . 31)
                 (september . 30)
                 (october   . 31)
                 (november  . 30)
                 (december  . 31)))

(define (sum lst) 
  (reduce + 0 lst))

(define (alist-keys alist) 
  (map car alist))

(define (alist-values alist) 
  (map cdr alist))

(define (alist-compact! alist)
  (let loop ((old-alist alist) (new-alist '()))
    (cond ((null? old-alist)                  new-alist)
          ((assoc (caar old-alist) new-alist) (loop (cdr old-alist) new-alist)))))

(define (month->days-in-year month)
  (sum (alist-values 
        (take-while (lambda (kv)
                      (not (eq? month (car kv))))
                    months))))
