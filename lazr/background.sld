;;;;
;;;; Manage a background thread.
;;;;
(define-library (lazr background)

  (export background-task
          background-task-start!
          background-task-stop!)

  (import (scheme base)
          (scheme write)
          (scheme show)
          ;; Multithreading
          (srfi 18))

  (begin

    ;;; A process that can be launched in the background, with graceful
    ;;; shutdown and startup.
    ;;;
    (define-record-type <background-task>
      (%background-task thread mutex setup teardown)
      background-task?

      ;; Protects the inner workings of this task.
      ;; Needed since both the internal task thread as well as the external
      ;; controllers will be attempting to modify this task
      (mutex background-task-mutex)

      ;; The internal task thread handle, or #f if not started.
      (thread background-task-thread
              %background-task-set-thread!)

      ;; A procedure that sets up any state for the task.
      (setup background-task-setup-procedure)

      ;; A procedure that attempts to gracefully shut down the task.
      (teardown background-task-teardown-procedure))

    ;; background-task procedure? procedure? -> background-task?
    (define (background-task setup teardown)
      (%background-task #f (make-mutex) setup teardown))

    ;; Internal helper procedure to lock the task and ensure that it gets
    ;; unlocked afterwards.
    (define-syntax with-background-task-lock
      (syntax-rules ()
        ((_ bgt body ...)
         (dynamic-wind (lambda () (mutex-lock! (background-task-mutex bgt)))
                       (lambda () body ...)
                       (lambda () (mutex-unlock! (background-task-mutex bgt)))))))


    (define (background-task-set-thread! bgt thunk)
      (with-background-task-lock
       bgt 
       (%background-task-set-thread! bgt (make-thread thunk))))
    
    (define (background-task-start! bgt . args)
      (background-task-set-thread! bgt
                                   (lambda ()
                                     (apply (background-task-setup-procedure bgt) args)))
      (thread-start! (background-task-thread bgt)))

    (define (background-task-stop! bgt . args)
      (with-background-task-lock bgt
                                 (apply (background-task-teardown-procedure bgt) args)
                                 (thread-join! (background-task-thread bgt))))))

