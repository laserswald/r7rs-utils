
(define-library (lazr check)

  (export define-record-type/checks)

  (import (scheme base))

  (begin

   ;; Define a record type that ensures that it's fields are of the correct type.
   (define-syntax define-record-type/checks
     (syntax-rules ()
      ((define-record-type/checks record-type-name (constructor . field-names) predicate . fields)
       (generate-fields
         (record-type-name (constructor . field-names) predicate)
         fields
         ()   ; internal field specifications for define-record-type
         ()   ; procedures to output, including constructor
         ())))) ; constructor check fragments
   
   (define-syntax generate-checked-mutator
     (syntax-rules ()
      ((_ mutator-name! valid? internal-mutator)
       (define (mutator-name! record value)
         (if (not (valid? value))
           (error (string-append 
                   (symbol->string 'mutator-name!)
                   ": Can't set value, does not pass check")
                  (list valid? value))
           (internal-mutator record value))))))
   
   (define-syntax generate-checked-accessor
     (syntax-rules ()
      ((_ accessor-name valid? internal-accessor)
       (define (accessor-name record)
         (let ((value (internal-accessor record)))
           (if (not (valid? value))
             (error "invalid type for " value)
             value))))))
   
   (define-syntax generate-constructor-check
     (syntax-rules ()
       ((_ field-name valid?)
        (unless (valid? field-name) 
          (error (string-append
                  (symbol->string 'field-name)
                  ": Can't set value, does not pass check")
                 (list valid? field-name))))))
   
   (define-syntax generate-constructor-defn 
     (syntax-rules ()
      ((_ raw-constructor constructor-name (ctor-arg ...) constructor-check ...)
       (define (constructor-name ctor-arg ...)
               constructor-check ...
               (raw-constructor ctor-arg ...)))))
   
   ;;; Generate field specifications and wrapper functions for type-checked fields.
   ;;;
   ;;; Accumulates two syntactic groups: the base record field specifications and 
   ;;; a list of generated procedures.
   (define-syntax generate-fields
     (syntax-rules ()
   
       ;; Base case: we are done, output our final declarations.
       ((_ record-details 
           () 
           field-specs
           procedures
           constructor-checks)
        (generate-constructor record-details field-specs procedures constructor-checks))
   
       ;; Generate a guarded accessor.
       ((_ record-details 
           (((field-name valid?) accessor-name) . more)
           field-specs 
           procedures
           constructor-checks)
        (generate-fields record-details
                         more
                         ((field-name internal-accessor) . field-specs)
                         ((generate-checked-accessor accessor-name valid? internal-accessor) . procedures)
                         ((generate-constructor-check field-name valid?) . constructor-checks)))
   
       ;; Generate a guarded accessor and a guarded mutator.
       ((_ record-details 
           (((field-name valid?) accessor-name mutator-name) . more) 
           field-specs 
           procedures
           constructor-checks)
        (generate-fields record-details
                         more
                         ((field-name internal-accessor internal-mutator) . field-specs)
                         ((generate-checked-accessor accessor-name valid? internal-accessor)
                          (generate-checked-mutator mutator-name valid? internal-mutator) . procedures)
                         ((generate-constructor-check field-name valid?) . constructor-checks)))
   
       ;; Generate an unrestricted accessor.
       ((_ record-details 
           ((field-name accessor-name) . more)
           field-specs
           procedures
           constructor-checks)
        (generate-fields record-details
                         more
                         ((field-name accessor-name) . field-specs)
                         procedures
                         constructor-checks))
   
       ;; Generate an unrestricted accessor and a mutator.
       ((_ record-details 
           ((field-name accessor-name mutator-name) . more) 
           field-specs
           procedures)
        (generate-fields record-details
                         more
                         ((field-name accessor-name mutator-name) . field-specs)
                         procedures
                         constructor-checks))))
   
   ;;;
   ;;; Generates a constructor that checks the incoming values for correctness.
   ;;;
   (define-syntax generate-constructor
     (syntax-rules ()
   
      ;; Base case. Add the generated constructor to the list of procedures to output, and pass it on to finally emit.
      ((_ (record-type-name (constructor ctor-arg ...) predicate)
          field-specs 
          procedures
          (constructor-check ...))
       (emit-checked-record-type 
        (record-type-name (raw-constructor ctor-arg ...) predicate)
        field-specs
        ((generate-constructor-defn raw-constructor constructor (ctor-arg ...) constructor-check ...)
         . procedures)))))
   
   (define-syntax emit-checked-record-type
     (syntax-rules ()
       ((_ (record-type-name (raw-constructor ctor-names ...) predicate)
           (field-specs ...) 
           (proc-defs ...))
        (begin
          (define-record-type record-type-name
            (raw-constructor ctor-names ...)
            predicate
            field-specs ...)
          proc-defs ...))
       ((_ . any)
        (syntax-error "emit-checked-record-type: invalid call" any))))
   
   
   
   #|
   (define-syntax define/checks
     (syntax-rules (=>)
       ;; Simple case: no arguments, no checks.
       ((_ (name) . body)
        (define (name) body))
   
       ((_ (name . formals) . body)
        (define/checks:collect-checks name formals () () body))))
   
   (define-syntax define/checks:collect-checks
     (syntax-rules ()
      ((_ proc-name ((check? arg) . formals) checks raw-args body)
       (define/checks:collect-checks proc-name 
                                     formals 
                                     ((define-checks:make-check) . checks)
                                     (arg . raw-args)))
      ((_ proc-name (arg . formals) checks raw-args body))))
   
   ;; Take the collected checks and emit the procedure with them
   (define-syntax define/checks:emit-procedure
     (syntax-rules ()
      ((_ proc-name (arg ...) (check ...) . body)
       (define (proc-name arg ...)
         check ...
         (begin body ...)))))
   |#
   
   ))
   
