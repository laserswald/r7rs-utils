
(define (write-records record-list port)
  (for-each (lambda (rec)
              (write-record rec port)
              (newline port))
            record-list))

(define (write-record record port)
  (rec-for-each (lambda (key value)
                  (display key port)
                  (display ": " port)
                  (display value port)
                  (newline port))
                record))
