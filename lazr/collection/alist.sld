
(define-library (lazr collection alist)
  (export alist
          acons

          alist-ref
          alist-keys
          alist-has-key
          alist-filter
          alist-select
          alist-values
          alist-trim
          alist-map)

  (import (scheme base) 
          (srfi 1))

  (begin

    (define (alist-ref alist key default)
      (let ((p (assoc key alist)))
        (if p (cdr p) default)))

    (define (acons key value alist)
      (cons (cons key value) alist))

    (define (alist . kvs)
      (cond
       ((odd? (length kvs))
        (error "alist: must have even number of arguments"))
       ((null? kvs) '())
       (else (acons (car kvs) 
                    (cadr kvs)
                    (apply alist (cddr kvs))))))

   ;; Return the accessible keys from the alist.
   (define (alist-keys alist)
     (fold (lambda (p acc)
             (lset-adjoin equal? acc (car p)))
           '()
           alist))
   
   ;; Does the alist have something associated with the key?
   (define (alist-has-key key alist)
     (member key (alist-keys alist)))
   
   ;; Filter out the associations that pass the predicate.
   (define (alist-filter pred? alist)
     (filter (lambda (p) 
               (pred? (car p)
                      (cdr p)))
             alist))

   ;; Create another alist with the same associations as alist, but
   ;; limited to the keys in the list.
   (define (alist-select keys alist)
     (alist-filter (lambda (k v) (member k keys))
                   alist))

   ;; Return the accessible values from the alist.
   (define (alist-values alist)
     (map (lambda (k) (assoc k alist))
          (alist-keys alist)))

   ;; Return a trimmed version of the alist, with 'shadowed' values removed.
   (define (alist-trim alist)
     (let ((trimmed '()))
       (for-each (lambda (p)
                   (unless (assoc (car p) trimmed)
                     (set! trimmed (cons p trimmed)))) 
                 alist)
       trimmed))
     
   
   (define (alist-map f al)
     (map (lambda (pr)
            (cons (car pr)
                  (f (car pr) (cdr pr))))
          al))))
   
