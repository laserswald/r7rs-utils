(define-library (lazr rwlock)
  (export make-readers-writer-lock
          readers-writer-lock?

          readers-writer-read-lock!
          readers-writer-read-unlock!
          call-with-read-lock
          with-read-lock

          readers-writer-write-lock!
          readers-writer-write-unlock!
          call-with-write-lock
          with-write-lock
          
          readers-writer-lock-writers-waiting)
  
  (import (scheme base)
          (srfi 18))
    
  (begin
   ;;; A concurrency mechanism for protecting data from multiple writers but enabling multiple readers
   ;;; without blocking.
   ;;;
   ;;; This implementation comes from Wikipedia.
   (define-record-type <readers-writer-lock>
     (%readers-writer-lock mutex condvar readers-active writers-waiting writer-active)
     readers-writer-lock?

     ;; Mutual exclusion to protect the internals of this lock.
     (mutex %rwl-mutex)
       
     ;; Condition variable used by threads waiting for readers/writers to finish up.
     (condvar %rwl-condvar)

     ;; The number of readers active.
     (readers-active %rwl-readers-active
                     %rwl-set-readers-active!)

     ;; The number of writers waiting for readers to finish.
     (writers-waiting readers-writer-lock-writers-waiting
                      %rwl-set-writers-waiting!)

     ;; Is there a writer actively writing?
     (writer-active %rwl-writer-active?
                    %rwl-set-writer-active!))
   
   ;;; Create a new readers-writer-lock.
   (define (make-readers-writer-lock)
     (%readers-writer-lock (make-mutex)
                           (make-condition-variable)
                           0
                           0
                           #f))

   ;;; Lock the readers-writer-lock for reading data.
   (define (readers-writer-read-lock! rwl)

     (unless (readers-writer-lock? rwl)
             (error "Not a readers-writer-lock: " rwl))

     (mutex-lock! (%rwl-mutex rwl))
     ;; If we have any writers waiting on the lock or currently working, we defer to them by waiting.
     ;; Since there are presumably many more readers, this will let writers get a word in edgewise,
     ;; as it were.
     (if (or (< 0 (readers-writer-lock-writers-waiting rwl))
             (%rwl-writer-active? rwl))
         (begin ;; Writers present
          ;; Release the mutex and wait on the condition variable
          (mutex-unlock! (%rwl-mutex rwl) (%rwl-condvar rwl))
          ;; when released from the condition variable, we attempt to get the lock again
          (readers-writer-read-lock! rwl))
         (begin
          ;; We are allowed to read! increment the reader count and then release the mutex.
          (%rwl-set-readers-active! rwl (+ 1 (%rwl-readers-active rwl)))
          (mutex-unlock! (%rwl-mutex rwl)))))
   
   ;;; Unlock the readers-writer-lock as a reader.
   (define (readers-writer-read-unlock! rwl)
     (unless (readers-writer-lock? rwl)
             (error "Not a readers-writer-lock: " rwl))
     (mutex-lock! (%rwl-mutex rwl))
     ;; Decrement our reader count.
     (%rwl-set-readers-active! rwl (- (%rwl-readers-active rwl) 1))
     ;; The last reader releases any writers from waiting.
     (when (zero? (%rwl-readers-active rwl))
       (condition-variable-broadcast! (%rwl-condvar rwl)))
     (mutex-unlock! (%rwl-mutex rwl)))

   (define (call-with-read-lock rwl thunk)
     (dynamic-wind
      (lambda () (readers-writer-read-lock! rwl))
      thunk
      (lambda () (readers-writer-read-unlock! rwl))))
  
   (define-syntax with-read-lock
     (syntax-rules ()
       ((_ rwl body1 . bodyn)
        (dynamic-wind
         (lambda () (readers-writer-read-lock! rwl))
         (lambda () body1 . bodyn)
         (lambda () (readers-writer-read-unlock! rwl))))))
   
   (define (readers-writer-write-lock! rwl)
     (unless (readers-writer-lock? rwl)
             (error "Not a readers-writer-lock: " rwl))
     (let loop ((waited #f))
       (mutex-lock! (%rwl-mutex rwl))
       (unless waited
         (%rwl-set-writers-waiting! rwl (+ 1 (readers-writer-lock-writers-waiting rwl))))
       ;; If we have readers or a writer active, we need to wait.
       (if (or (< 0 (%rwl-readers-active rwl))
               (%rwl-writer-active? rwl))
           (begin
            (mutex-unlock! (%rwl-mutex rwl) (%rwl-condvar rwl))
            (loop #t))
           (begin
            (%rwl-set-writers-waiting! rwl (- (readers-writer-lock-writers-waiting rwl) 1))
            (%rwl-set-writer-active! rwl #t)
            (mutex-unlock! (%rwl-mutex rwl))))))
   
   (define (readers-writer-write-unlock! rwl)
     (unless (readers-writer-lock? rwl)
             (error "Not a readers-writer-lock: " rwl))
     (mutex-lock! (%rwl-mutex rwl))
     (%rwl-set-writer-active! rwl #f)
     (condition-variable-broadcast! (%rwl-condvar rwl))
     (mutex-unlock! (%rwl-mutex rwl)))

   (define (call-with-write-lock rwl thunk)
     (dynamic-wind 
      (lambda () (readers-writer-write-lock! rwl))
      thunk
      (lambda () (readers-writer-write-unlock! rwl))))

   (define-syntax with-write-lock
     (syntax-rules ()
       ((_ rwl body1 . bodyn)
        (dynamic-wind
         (lambda () (readers-writer-write-lock! rwl))
         (lambda () body1 . bodyn)
         (lambda () (readers-writer-write-unlock! rwl))))))
   
   ))
