
(define-record-type <reduced>
  (reduced value)
  reduced?
  (value unreduce))

(define (ensure-reduced value)
  (if (reduced? value) value (reduced value)))

(define transduce
  (case-lambda
    ((folder xform collector iterable)
     (transduce folder xform collector (collector) iterable))
    ((folder xform collector sentinel iterable)
     (let* ((xf (xform collector))
            (result (folder xf sentinel iterable)))
       (xf result)))))

(define (list-fold f sentinel xs)
  (if (null? xs)
    sentinel
    (let ((x (f sentinel (car xs))))
      (if (reduced? x)
        (unreduce x)
        (list-fold f x (cdr xs))))))

(define list-reducer
  (case-lambda
   (() '())
   ((result-so-far) result-so-far)
   ((result-so-far input) (cons input result-so-far))))

(define (collect-first default)
  (let ((found-first #f))
    (case-lambda
     (() default)
     ((result-so-far) result-so-far)
     ((result-so-far input)
      (if found-first 
        result-so-far
        (begin 
         (set! found-first #t)
         input))))))

