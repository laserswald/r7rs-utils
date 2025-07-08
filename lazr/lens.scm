
(define-library (lazr lens)
  (export <lens>
          lens
          lens?
          lens-view
          lens-update
          lens-viewer
          lens-updater
          lens-compose
          make-record-lenses)
  (import (lazr behavior))

  (begin

    (define-behavior-type <lens>
      (lens viewer updater)
      lens?
      (viewer (lens-view lens subject) lens-viewer)
      (updater (lens-update lens subject new-value) lens-updater))

    (define (lens-compose outer-lens inner-lens)
      (lens 
       (lambda (v)
         (lens-view inner-lens (lens-view outer-lens v)))
       (lambda (v x)
         (let ((inner (lens-update inner-lens (lens-view outer-lens v) x)))
           (lens-update outer-lens v inner)))))

    (define (make-record-lenses constructor recognizer? . accessors)

      ;; We mostly need to look these up by position, so let's make that fast.
      (let ((accessors (list->vector accessors))
            (lenses '())) ; Collect the lenses here, then return them in a big values at the end

        (do ((i 0 (+ i 1)))
            ((= (vector-length accessors))
             ; return our lenses
             (apply values (reverse lenses)))

          (let ((current-accessor (vector-ref accessors i)))
               ((new-lens (make-lens 
                           ; accessor
                           (lambda (v) (current-accessor v))
                           ; updater
                           (lambda (v x) 
                             (constructor)))))
            (set! lenses 
                  (cons new-lens lenses))))))))

