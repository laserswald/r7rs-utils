
;;;;
;;;; Provide the SCSH epf process sublanguage to any POSIX-compatible Scheme implementation
;;;;
(define-library (compat process)

  (export exec-epf
          &
          run)

  (import (scheme base)
          (scheme file))
  
  ;;; To add more systems, define three procedures:
  ;;; (%fork) that will fork the process
  ;;; (%wait integer?) that will wait for a process to finish
  ;;; (%exec string? (list-of string?)) that will replace the current process
  ;;; (%pipe) -> (values input-port? output-port?)
  ;;; (%dup fromport toport) : move the port's file descriptor to the given integer
  
  (cond-expand
   (gauche 
    (import (gauche base))
    (begin 
     (define %fork sys-fork)
     (define (%wait pid)
       (call-with-values 
        (lambda () (sys-waitpid pid))
        (lambda (child-pid exit-status) exit-status)))
     (define %exec sys-exec)
     (define %pipe sys-pipe)
     (define (%dup from to)
       (port-fd-dup! (cond ((input-port? from) 
                            (open-input-fd-port to))
                           ((output-port? from)
                            (open-output-fd-port to)))
                     from)))))

  (begin
   
   (define (->string component)
     (cond ((string? component)  component)
           ((integer? component) (integer->string component))
           ((symbol? component)  (symbol->string component))
           (else (error "can't use value as a command name or argument: " component))))
   
   (define (exec-normalized program arguments)
     (%exec (->string program)
            (map ->string arguments)))

   (define (run-piped command . arguments)
     (let-values 
       (((input-in  input-out)   (%pipe))
        ((output-in output-out) (%pipe))
        ((error-in  error-out)   (%pipe)))
       
       (let ((pid (%fork)))
         (if (zero? pid)
           (begin
            ;; Close the wrong sides ofthe ports
            (close-port input-out)
            (close-port output-in)
            (close-port error-in)
            (%dup input-in 0)
            (%dup output-out 1)
            (%dup error-out 2)
            (%exec command arguments))
           (begin
            (close-port input-in)
            (close-port output-out)
            (close-port error-in)
            (values pid input-out output-in error-in))))))


   ;;; Replace the current process with the described process.
   (define-syntax exec-epf

     (letrec-syntax
       ;;; Set up the redirections to stdin, stdout, and stderr for the process.
       ((set-up-redirections
         (syntax-rules (> <)
           ;; base case: we are done messing with ports
           ((_ body)
            body)

           ((_ body (> file-name) . redirects)
            (let ((output-file (open-output-file file-name)))
              (%dup output-file 1)
              (set-up-redirections body . redirects)))

           ((_ body (< file-name) . redirects)
            (let ((input-file (open-input-file file-name)))
              (%dup input-file 0)
              (set-up-redirections body . redirects)))))

        (run-process-form
         (syntax-rules (begin | |+ epf)

           ;; Evaluate the scheme code.
           ((_ (begin . scheme-code))
            (begin 
             scheme-code))

           ;; Simple pipelines.
                       
           ;; Execute a process.
           ((_ ((prog arg1) . args))
            (exec-normalized `prog `(arg1 . args)))

           ((_ (prog . args))
            (run-process-form ((prog prog) . args)))

        )))


       ;; Entry point.
       (syntax-rules ()
         ((exec-epf process-form redirections)
          (begin 
           (set-up-redirections (run-process-form process-form)
                                redirections)))
         ((exec-epf process-form)
          (run-process-form process-form)))))

   ;;; Run the process and wait for it to finish.
   (define-syntax run
     (syntax-rules ()
       ((run . epf)
        (%wait (& . epf)))))

   ;;; Run the process in the background and return it's <process> object
   (define-syntax &
     (syntax-rules ()
       ((& . epf)
        (let ((pid (%fork)))
          (if (zero? pid)
            (exec-epf . epf)
            pid)))))

))
