(define-library (lazr priority-queue)

  (export priority-queue?
          make-priority-queue
          priority-queue-adjoin
          priority-queue-empty?)

  (import (scheme base))

  (begin
   (define-record-type <priority-queue>
     (make-priority-queue priority-comparator data)
     priority-queue?
     (priority-comparator priority-queue-comparator)
     (data priority-queue-data))
     
   (define (priority-queue-adjoin pq priority val))))
