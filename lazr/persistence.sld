
(define-library (lazr persistence)

  (export persistor persistor?
          store! persistor-store-proc
          load!  persistor-load-proc

          alist-file-persistor)

  (import (scheme base)
          (lazr behavior)
          (scheme file)
          (scheme read)
          (scheme write)
          (scheme list))

  (begin
    
    ;;;; Represents a set of functions to load and store data from a persistence backend.
    (define-behavior-type <persistor>
      (persistor store load)
      persistor?
      (store (store! persistor identifier entity) persistor-store)
      (load (load! persistor identifier) persistor-load))

    ;;;; Persistor that saves Scheme `read`-able data to a file.
    ;;;;
    ;;;; Easy to use and highly available.
    (define (alist-file-persistor filename)

      ;; Read the association list from the file.
      (define (read-assocs)
        (if (not (file-exists? filename))
            '()
            (with-input-from-file filename
              (lambda ()
                (let ((alist (read)))
                  (if (eof-object? alist) '() alist))))))

      (define (store! persistor identifier entity)
        (let ((associations (read-assocs)))
          (with-output-to-file filename
            (lambda ()
              (write (cons (cons identifier entity)
                           associations))))))

      (define (load! persistor identifier)
        (assoc identifier (read-assocs)))

      (persistor store! load!))))
