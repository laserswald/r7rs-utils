(define-library (seafoam priority-queue)
  (export priority-queue?
          make-priority-queue
          priority-queue-adjoin
          priority-queue-ref
          priority-queue-empty?)
  (import (scheme base))
  (begin
   (define-record-type <priority-queue>
     (make-priority-queue priority-comparator)
     priority-queue?
     (priority-comparator priority-queue-comparator))
     
   (define (priority-queue-adjoin pq priority val))))
