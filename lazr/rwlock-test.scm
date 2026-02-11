(import (scheme base))
(import (scheme write))
(import (scheme file))
(import (scheme vector))
(import (srfi 18)) ; Multithreading
(import (srfi 27)) ; Randomness
(import (srfi 78)) ; Lightweight testing
(import (lazr debug))
(import (lazr rwlock))

(define-record-type <stats>
  (stats mtx count total)
  stats?
  (mtx stats-mutex)
  (count stats-count stats-set-count!)
  (total stats-total stats-set-total!))

(define (stats-tally! stats lock-time)
  (mutex-lock! (stats-mutex stats))
  (stats-set-count! stats (+ 1 (stats-count stats)))
  (stats-set-total! stats (+ lock-time (stats-total stats)))
  (mutex-unlock! (stats-mutex stats)))

(define rwl (make-readers-writer-lock))
(check (readers-writer-lock? rwl) => #t)

(define ascending-vec
  (vector-unfold (lambda (idx seed)
                   (values idx (+ idx 1))) 
                 1000
                 1))

(define (vector-for-each-index f v)
  (do ([i 0 (+ i 1)])
      [(= i (vector-length v)) #t]
    (f i)))

(define (repeat n f)
  (do ([i 0 (+ i 1)])
      [(= i n) #t]
    (f)))

(define (random-sleep)
  (thread-sleep! (seconds->time (+ (random-real)
                                   (time->seconds (current-time))))))

;; Writer thread implementation
(define (writer id)
  (lambda ()
    (repeat 20
      (lambda ()
        (random-sleep)
        (debug-show "Writer awoke: " id nl)
        (with-write-lock rwl
          (debug-show "Writer got lock: " id nl)
          (vector-for-each-index
           (lambda (i)
             (vector-set! ascending-vec i (+ 1 (vector-ref ascending-vec i))))
           ascending-vec))
          (debug-show "Writer finished: " id nl)
          ))))

;; Reader thread implementation
(define (reader id)
  (lambda ()
    (repeat 20
      (lambda ()
        (random-sleep)
        (with-read-lock rwl
          (do ((i 0 (+ i 1)))
              ((= i (- (vector-length ascending-vec) 1)) 
               #f)
            (unless (= (vector-ref ascending-vec i)
                       (- (vector-ref ascending-vec (+ i 1)) 1))
              (error "RWL implementation invalid"))))))))

(define readers (make-vector 100))
(vector-for-each-index 
 (lambda (i)
   (vector-set! readers i (make-thread (reader i) (string-append "rdr-" (number->string i)))))
 readers)

(define writers (make-vector 8))
(vector-for-each-index 
 (lambda (i)
   (vector-set! writers i (make-thread (writer i) (string-append "wrt-" (number->string i)))))
 writers)


(define (thread-start-all! threadvec)
  (vector-for-each thread-start! threadvec))
(define (thread-join-all! threadvec)
  (guard (exn ((uncaught-exception? exn)
               (uncaught-exception-reason exn))
              ((abandoned-mutex-exception? exn)
               (raise (abandoned-mutex-exception-mutex exn)))
              (else (raise exn)))
    (vector-for-each thread-join! threadvec)))

(random-source-randomize! default-random-source)
    
(thread-start-all! readers)
(thread-start-all! writers)

(thread-join-all! readers)
(thread-join-all! writers)

(check (readers-writer-lock-writers-waiting rwl) => 0)

