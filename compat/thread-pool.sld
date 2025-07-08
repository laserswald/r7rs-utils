
(define-library (compat thread-pool)
  
  (import (scheme base) 
          (scheme ideque)
          ; Basic multi-tasking
          (srfi 18))

  (export make-thread-pool
          thread-pool-count
          thread-pool-start!
          thread-pool-stop!
          make-work-queue)

  (begin

    ;;; A queue of work units (implemented as thunks) that may be shared
    ;;; between many threads.
    ;;;
    ;;; 
    (define-record-type <work-queue>
      (%make-work-queue mutex items)
      work-queue?
      (mutex work-queue-mutex)
      (items work-queue-items set-work-queue-items!))
   
    (define (make-work-queue)
      (%make-work-queue (make-mutex 'work-queue)
                        (list)))
   
    (define (work-queue-enqueue wq data)
      ())

    (define (work-queue-dequeue))

    ;;; A set of threads that all perform the same task, spread across many CPUs.
    ;;;
    ;;; Thread pools consist of N worker threads and 1 manager thread. The manager
    ;;; is tasked with pulling a work unit and assigning it to each worker, as well as
    ;;; performing cleanup actions like `thread-join!`-ing all the worker threads.
    (define-record-type <thread-pool>
        (%make-thread-pool count thunk manager threads)
        thread-pool?

      ;; The number of workers in this thread-pool.
      (count thread-pool-count)

      ;; Procedure used as the entry point for each thread. 
      (thunk thread-pool-thunk)

      ;; Thread that performs tasks for the entire pool: setup, cleanup,
      ;; work assignment, etc.
      (manager thread-pool-manager
               set-thread-pool-manager!)

      ;; Vector of threads that are working.
      (threads thread-pool-threads
               set-thread-pool-threads!)

      ;; The queue of work units that workers will draw from. 
      (work thread-pool-work
            set-thread-pool-work!)

      ;; Mutual-exclusion object for the work unit queue. 
      (work-mutex thread-pool-work-mutex
                  set-thread-pool-work-mutex!))

    (define (make-thread-pool count thunk)
      (let ((pool (%make-thread-pool count thunk (make-vector count (make-thread thunk)))))
        (set-thread-pool-manager! pool (make-thread thread-pool-manage-threads))
        pool))

    (define (make-thread-pool-worker work-queue)
      (lambda ()
        ()))

    ;;; Entry point for the thread-pool's manager thread.
    (define (thread-pool-manage-threads thread-pool)
      ())

    (define (thread-pool-start! thread-pool)
      (thread-start! (thread-pool-manager thread-pool)))

    (define (thread-pool-stop! thread-pool)
      (vector-for-each thread-join! (thread-pool-threads thread-pool))
      (thread-join! (thread-pool-manager thread-pool)))))

    
