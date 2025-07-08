;;;;
;;;;

(define-library (lazr triple-model)

  (import (scheme base)
          (chibi generic))

  (export
   save-model!
   find-models
   get-model
   define-model)

  (begin
    ;;;
    ;;; Save a model to the nstore.
    ;;;
    (make-generic save-model!)

    ;;;
    ;;; Find models that match the given constraints.
    ;;;
    (make-generic find-models)

    ;;;
    ;;; Get a model with an identifier.
    ;;;
    (make-generic get-model)

    (define-syntax define-save-model-procedure
      (syntax-case ()
        ((_ model model-predicate?)
         (define-generic (save-model! transaction (model model-predicate?))
             (for-each (lambda (field-name)
                         (nstore-add! transaction 
                                      triple-store 
                                      (model-id model) 
                                      (string->symbol (string-append model-name "/" field-name))
                                      ((model-field-getter model field-name) model)))
                       (fields-list fields ...))))))

    (define-syntax define-model
      (syntax-case (has-a has-many)
        ((_ model-name 
            (model-constructor constructor-args ...) 
            model-predicate 
            field-specs ...)
         (begin
           (define-record-type model-name
             (model-constructor)
             model-predicate
             (fields-list fields ...))))))))

