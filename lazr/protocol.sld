;;;; Protocols for separating interface from implementation
(define-library (lazr protocol)
  (export define-protocol)

  (import (scheme base))

  (begin 
    ;;; Define a named abstraction of functionality.
    ;;;
    ;;; (define-protocol <record-type-descriptor>
    ;;;   make-implementation recognizer?
    ;;;   (method-field (method implementation args...) method-accessor) ...)
    ;;;
    ;;; Defines a new type (the implementation type) with a constructor and recognizer,
    ;;; along with procedures that users of the abstraction will use.
    ;;;
    ;;; In the case of protocols with a single procedure, it's usually enough to
    ;;; dispense with the abstraction barrier and just use the procedure itself.
    ;;; For example, a `Functor` protocol may not be necessary since most types
    ;;; will define a single `map` procedure.
    ;;;
    ;;; Other examples include the R7RS comparator, etc.
    (define-syntax define-protocol
      (syntax-rules ()
       ((_ <protocol-type> construct implementation?
           (method-field (method-name impl . method-args) method-accessor) ...)

        (begin
          ;; Protocols are represented as records, with each field of the record
          ;; storing the particular implementation of the method.
          ;;
          ;; Accessors are added so that protocols can be dissected and recombined
          ;; at will.
          (define-record-type <protocol-type>
            (construct method-field ...)
            implementation?
            (method-field method-accessor) ...)

          ;; Unwraps the implementation's method and calls it.
          ;;
          ;; Also passes the implementation for calling other implementations.
          (define (method-name impl . method-args)
            (unless (implementation? impl)
              (error (string-append (symbol->string 'method-name)
                                    ": not an implementation of protocol "
                                    (symbol->string '<protocol-type>)
                                    "")
                     impl))
            (apply (method-accessor impl)
                   (list impl . method-args))) ...))))))

