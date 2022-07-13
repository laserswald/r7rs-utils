;;;;
;;;; Copyright (c) 2022 Ben Davenport-Ray <me@lazr.space>
;;;;
;;;; Permission to use, copy, modify, and distribute this software for any
;;;; purpose with or without fee is hereby granted, provided that the above
;;;; copyright notice and this permission notice appear in all copies.
;;;;
;;;; THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
;;;; WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
;;;; MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
;;;; ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
;;;; WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
;;;; ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
;;;; OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
;;;;

;;;;
;;;; This library defines generic procedures with around the same functionality as
;;;; the generic procedures in Hanson and Sussman's Software Design for Flexibility.
;;;;

(define-library (seafoam generic)

  (export define-generic/simple
          define-method)

  (import (seafoam metadata)
          (scheme comparator)
          (scheme list))

  (include "dispatch-store.scm")

  ; Simple, fast, no shenanigans dispatcher.
  (include "simple-dispatch.scm")
  
  (begin
   ;;;
   ;;; Generic procedures.
   ;;;
   (define-record-type <generic-metadata>
     (make-generic-metadata name arity dispatch-store default-handler)
     generic-metadata?
     (name generic-metadata-name)
     (arity generic-metadata-arity)
     (dispatch-store generic-metadata-dispatch-store)
     (default-handler generic-metadata-default-handler))

   (define-values
     (*generic-metadata*
      set-generic-procedure-metadata!
      generic-procedure-metadata)
     (make-metadata (make-default-comparator)
                    generic-metadata?))

   (define (generic-metadata-get-handler metadata args)
     (unless (generic-metadata? metadata)
             (error "Expected generic-metadata" metadata))
     (or (dispatch-store-get-handler
           (generic-metadata-dispatch-store metadata)
           args)
         (generic-metadata-default-handler metadata)))

   (define (generic-procedure-constructor dispatch-store-maker)
     (lambda (name arity default-handler)
       (let ((metadata
              (make-generic-metadata
                name arity (dispatch-store-maker)
                (or default-handler
                    (error-generic-procedure-handler name)))))
         (define (the-generic-procedure . args)
           (generic-procedure-dispatch metadata args))
         (set-generic-procedure-metadata! the-generic-procedure
                                          metadata)
         the-generic-procedure)))

   (define (error-generic-procedure-handler name)
     (lambda args
       (error "Generic procedure error: no such method for arguments in" name)))

   (define (generic-procedure-dispatch metadata args)
     (let ((handler 
            (generic-metadata-get-handler metadata args)))
       (apply handler args)))

   (define (generic-procedure-add-handler! generic-procedure applicability handler)
     (let ((store (generic-metadata-dispatch-store
                   (generic-procedure-metadata generic-procedure))))
       (dispatch-store-add-handler! store applicability handler)
       generic-procedure))

   (define simple-generic-procedure
     (generic-procedure-constructor make-simple-dispatch-store))

   (define-syntax define-generic/simple
     (syntax-rules ()
       ((_ (name . args) default)
        (define name (simple-generic-procedure 'name (length 'args) default)))
       ((_ (name . args))
        (define-generic/simple (name args) #f))))

   (define-syntax define-method
     (syntax-rules ()
       ((define-method (name (predicate arg) ...) body)
        (generic-procedure-add-handler! name 
                                        (list predicate ...)
                                        (lambda (arg ...) body)))))))

