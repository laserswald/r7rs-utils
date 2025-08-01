(import (scheme file))
(import (lazr persistence))

;;; here we use the file with an alist persistor.

(define db-file "persistence-test.sexp")
(when (file-exists? db-file) (delete-file db-file)) 

(define db (alist-file-persistor db-file))

;; Persistors answer #t to the persistor predicate
(check (persistor? db) => #t)

;; We cleared the sample persistor above, so this should be false.
(check (persistor-load db 'hello) => #f)

;; Storing a key and value should make it visible to -load
(persistor-store! db 'hello 'world)
(check (persistor-load db 'hello) => 'world)

;; Removing it again and ensuring that the key is no longer there
(persistor-remove! db 'hello)
(check (persistor-load db 'hello) => #f)

