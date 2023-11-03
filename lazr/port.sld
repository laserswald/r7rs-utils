
(define-library (lazr port)
  (export 
   port-fold 
   port-map 
   port->lines 
   read-word)

  (import 
   (scheme base)
   (scheme case-lambda)
   (scheme char)
   (scheme read))

  (begin

   (define (port-fold port knil kons reader)
     (let loop ((item (reader port))
                (accum knil))
       (if (eof-object? item)
           accum
           (loop (reader port)
                 (kons item accum)))))
   
   (define (port-map port reader)
     (reverse (port-fold port '() cons reader)))
   
   (define (port->lines port) 
     (port-map port read-line))
   
   (define read-word
    (case-lambda
     (() (read-word (current-input-port)))
     ((port)
      (let loop ((chars '())
                 (c (read-char port)))
        (cond ((eof-object? c)
               (if (null? chars) c chars))
              ((char-whitespace? c)
               (if (null? chars)
                 (loop '() (read-char port))
                 (list->string (reverse chars))))
              (else
               (loop (cons c chars)
                     (read-char port))))))))

   ))
