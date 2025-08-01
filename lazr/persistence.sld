
(define-library (lazr persistence)

  (export make-persistor
          persistor?

          persistor-load  persistor-load-proc
          persistor-store! persistor-store!-proc
          persistor-remove! persistor-remove!-proc

          alist-file-persistor)

  (import (scheme base)
          (scheme file)
          (scheme read)
          (scheme write)
          (scheme list)

          (lazr protocol))

  (begin
    
    ;;; Represents a set of functions to load and store data from a persistence backend.
    (define-protocol <persistor> make-persistor persistor?

      ;; Load an entity from the persistence backend.
      ;;
      ;; Returns #f if there is no entity with that identifier.
      (load (persistor-load persistor identifier)
            persistor-load-procedure)

      ;; Store the entity to the persistence backend. 
      (store! (persistor-store! persistor identifier entity)
              persistor-store-procedure)

      ;; Remove an entity from the persistence backend.
      (remove! (persistor-remove! persistor identifier)
               persistor-remove!-procedure))


    ;;; Create a persistor that saves items into an alist written to a file.
    ;;;
    ;;; Easy to use and highly available.
    (define (alist-file-persistor filename)

      ;; Read the association list from the file.
      (define (read-assocs)
        (if (not (file-exists? filename))
            '()
            (with-input-from-file filename
              (lambda ()
                (let ((alist (read)))
                  (if (eof-object? alist) '() alist))))))



      (define (load persistor identifier)
        (let ((association (assoc identifier (read-assocs))))
          (and association (cdr association))))     


      (define (store! persistor identifier entity)
        (let ((associations (read-assocs)))
          (with-output-to-file filename
            (lambda ()
              (write (cons (cons identifier entity)
                           associations))))))

      (define (remove! persistor identifier)
        (let ((associations (filter (lambda (association)
                                      (not (equal? identifier (car association))))
                                    (read-assocs))))
          (with-output-to-file filename
            (lambda ()
              (write associations)))))
        

      (make-persistor load store! remove!))))
