(define-library (lazr notifier)

  (export make-notifier
          notifier?
          listen-to
          notify!)

  (import (scheme base)
          (scheme hash-table)
          (scheme comparator))

  (begin
   (define-record-type <notifier>
     (%notifier hook-mapping)
     notifier?
     (hook-mapping notifier-hooks
                   notifier-set-hooks!))
   
   (define (make-notifier)
     (%notifier (make-hash-table (make-default-comparator))))

   (define (listen-to notifier event handler)
     (hash-table-update! (notifier-hooks notifier) 
                         event
                         (lambda (old-hooks) (cons handler old-hooks)) 
                         list))
   
   (define (notify! notifier event . args)
     (let ((hooks (hash-table-ref/default (notifier-hooks notifier) event '())))
       (for-each (lambda (hook) (apply hook args)) hooks)))))
