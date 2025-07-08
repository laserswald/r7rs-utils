;;;
;;; Protocols: flexible dynamic dispatch for arbitrary types
;;;
(define-library (protocol)

  (export protocol?
          define-protocol
          define-implementation
          protocol-conformant?)

  (import (scheme base)
          (scheme list)
          (scheme hash-table))
  (begin

   ;;;; An implementation of 
   (define-record-type <implementation>
     (make-implementation recognizer methods)
     implementation?
     (recognizer implementation-recognizer)
     (methods implementation-methods))
   
   (define (implementation-accepts? implementation value)
     ((implementation-recognizer implementation) value))
   
   (define (make-protocol-impl-table) (list))

   (define (protocol-impl-table-find protocol-impl-table dispatchee)
     (find (lambda (impl)
             (implementation-accepts? impl dispatchee))
           protocol-impl-table))
   
   (define (protocol-impl-adjoin! protocol-impl implementation)
     (cons implementation protocol-impl))

   ;;;;
   ;;;; A collection of methods
   ;;;;
   (define-record-type <protocol>
     (%make-protocol name method-names implementations)
     protocol?
     (name protocol-name)
     (method-names protocol-method-names)
     (implementations protocol-implementations protocol-set-implementations!))
   
   (define (make-protocol name method-names)
     (%make-protocol name method-names (make-protocol-impl-table)))
   
   (define (find-method-slot protocol method)
     (let loop ((i 0)
                (names (protocol-method-names protocol)))
       (when (null? names)
         (error "no such method for protocol" (protocol-name protocol) method))
       (if (symbol=? method (car names))
         i
         (loop (+ 1 i) (cdr names)))))
  
   (define (protocol-add-implementation! protocol implementation)
     (protocol-set-implementations! protocol 
                                    (protocol-impl-adjoin! (protocol-implementations protocol)
                                                           implementation)))
   
   (define (protocol-conformant? protocol value)
     (protocol-impl-table-find (protocol-implementations protocol) value))
   
   (define-syntax define-implementation
     (syntax-rules ()
       ((_ proto recognizer (procedures ...))
        (protocol-add-implementation! proto 
                                      (make-implementation recognizer (vector (procedures ...)))))))

   (define (protocol-apply protocol method . args)
     (let ((implementation (protocol-impl-table-find (protocol-implementations protocol) (car args))))
       (apply (vector-ref (implementation-methods implementation) 
                          (find-method-slot protocol method))
              args)))
   
   (define (make-protocol-method-dispatcher protocol method-name)
     (let ((method-index (find-method-slot protocol method-name)))
       (lambda args
         (let ((implementation (protocol-impl-table-find (protocol-implementations protocol) (car args))))
           (unless implementation
                   (error "No implementation for value" (car args)))
           (apply (vector-ref (implementation-methods implementation) 
                              method-index)
                  args)))))
   
   (define-syntax define-protocol-dispatcher
     (syntax-rules ()
       ((_ name proto)
        (define name (make-protocol-method-dispatcher proto 'name)))))
   
   (define-syntax define-protocol-dispatchers
     (syntax-rules ()
       ((_ protocol (method-names ...))
        (define-protocol-dispatchers protocol (method-names ...) ()))
       ((_ protocol () (declarations ...))
        (begin declarations ...))
       ((_ protocol (method-name . methods) declarations)
        (define-protocol-dispatchers protocol methods ((define-protocol-dispatcher method-name protocol) . declarations)))))
   
   (define-syntax syntax->quoted-list
     (syntax-rules ()
       ((_ items)
        (syntax->quoted-list items ()))
       ((_ () (quoteds ...))
        (list quoteds ...))
       ((_ (item . rest) quoteds)
        (syntax->quoted-list rest ('item . quoteds)))))

   (define-syntax define-protocol
     (syntax-rules ()
       ((_ name recognizer (methods ...))
        (begin (define name (make-protocol 'name (syntax->quoted-list (methods ...))))
               (define recognizer (lambda (x)
                                    (protocol-conformant? name x)))
               (define-protocol-dispatchers name (methods ...))))))))
