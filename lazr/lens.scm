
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

    ;;; A protocol for immutably viewing and updating members of a data structure.
    ;;;
    ;;; The member that a lens manipulates is normally called the 'subject', and
    ;;; the lens is said to 'focus on' the subject.
    ;;;
    ;;; Using lenses differs from normal mutation in that a lens update returns
    ;;; a new value instead of modifying the subject.
    (define-protocol <lens> lens lens?
      (view (lens-view lens subject) lens-viewer)
      (update (lens-update lens subject new-value) lens-updater))

    ;;; Creates a lens focused on a nested data member.
    (define (lens-compose outer-lens inner-lens)
      (lens 
       (lambda (v)
         (lens-view inner-lens (lens-view outer-lens v)))
       (lambda (v x)
         (let ((inner (lens-update inner-lens (lens-view outer-lens v) x)))
           (lens-update outer-lens v inner)))))

    ;;; Creates lenses that immu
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
                           ; view
                           (lambda (v) (current-accessor v))
                           ; update
                           (lambda (v x) 
                             ;; 
                             (apply constructor
                                    (map (lambda (accessor) (accessor v))
                                         (vector->list (vector-append
                                                        (vector-copy accessors 0 i)
                                                        (vector-copy accessors (+ 1 i))))))))))
            (set! lenses 
                  (cons new-lens lenses))))))))

