
;;;
;;; Create a dispatcher with an extra
;;;

(define default-storage-dispatcher
  (make-combining-dispatcher simple-storage-dispatcher simple-storage-add! combine-methods/next))
   
