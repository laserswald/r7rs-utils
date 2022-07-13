
(define-library (lazr recdb)
  (export rec
          rec-ref
          rec-adjoin
          rec-fields
          read-records
          write-records
          write-record)

  (import (scheme base)
          (scheme file)
          (scheme read)
          (scheme write)
          (scheme load)

          (srfi 1) ;(scheme list)
          (srfi 135) ; (scheme text)
          (srfi 125) ; (scheme hash-table)
          (srfi 128) ; (scheme comparator)
          (srfi 113) ; (scheme set)

          (lazr paragraph)
          (lazr assume)
          (lazr ports))
  
  (include "rec/base.scm")
  (include "rec/record-descriptor.scm")
  (include "rec/record-set.scm")

  (begin
   (define (read-records port)
     (map paragraph->record (port->paragraphs port)))

   (define (paragraph->record paragraph)
     (apply rec (map line->field-pair paragraph)))

   (define (line->field-pair line)
     (let ((name+value (map textual->string (textual-split line ": "))))
       (cons (car name+value)
             (textual->string (textual-join (cdr name+value) ": ")))))

   (define (write-records record-list port)
     (for-each (lambda (rec)
                 (write-record rec port)
                 (newline port))
               record-list))

   (define (write-record record port)
     (hash-table-for-each
      (lambda (key value)
       (display key port)
       (display ": " port)
       (display value port)
       (newline port))
      record))))


