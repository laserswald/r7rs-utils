
;;;
;;; A scheme record for holding a recutils record descriptor.
;;;
(define-record-type <record-descriptor>
    (%make-record-descriptor name mandatory-fields allowed-fields prohibited-fields unique-fields
                            key-field documentation field-types autoincrement-fields
                            sort size constraints confidential)
    record-descriptor?
  (name                 record-descriptor-name                 record-descriptor-set-name!)
  (mandatory-fields     record-descriptor-mandatory-fields     record-descriptor-set-mandatory-fields!)
  (allowed-fields       record-descriptor-allowed-fields       record-descriptor-set-allowed-fields!)
  (prohibited-fields    record-descriptor-prohibited-fields    record-descriptor-set-prohibited-fields!)
  (unique-fields        record-descriptor-unique-fields        record-descriptor-set-unique-fields!)
  (key-field            record-descriptor-key-field            record-descriptor-set-key-field!)
  (documentation        record-descriptor-documentation        record-descriptor-set-documentation!)
  (field-types          record-descriptor-field-types          record-descriptor-set-field-types!)
  (autoincrement-fields record-descriptor-autoincrement-fields record-descriptor-set-autoincrement-fields!)
  (sort                 record-descriptor-sort                 record-descriptor-set-sort!)
  (size                 record-descriptor-size                 record-descriptor-set-size!)
  (constraints          record-descriptor-constraints          record-descriptor-set-constraints!)
  (confidential         record-descriptor-confidential         record-descriptor-set-confidential!))

(define (make-record-descriptor name)
  (%make-record-descriptor
   name
   (set string-comparator) ; mandatory-fields
   (set string-comparator) ; allowed-fields
   (set string-comparator) ; prohibited-fields
   (set string-comparator) ; unique-fields
   #f ; key-field
   #f ; documentation
   (list) ; field-types
   (hash-table string-comparator) ; autoincrement-fields
   #f ; sort
   #f ; size
   #f ; constraints
   #f)) ; confidential
   

(define-values (record-descriptor-add-mandatory!
                record-descriptor-remove-mandatory!
                record-descriptor-mandatory-field?)
 (make-field-set-accessors+mutators 
  record-descriptor-mandatory-fields
  record-descriptor-set-mandatory-fields!))

(define-values (record-descriptor-add-allowed!
                record-descriptor-remove-allowed!
                record-descriptor-allowed-field?)
 (make-field-set-accessors+mutators 
  record-descriptor-allowed-fields
  record-descriptor-set-allowed-fields!))

(define-values (record-descriptor-add-prohibited!
                record-descriptor-remove-prohibited!
                record-descriptor-prohibited-field?)
 (make-field-set-accessors+mutators 
  record-descriptor-prohibited-fields
  record-descriptor-set-prohibited-fields!))

(define-values (record-descriptor-add-unique!
                record-descriptor-remove-unique!
                record-descriptor-unique-field?)
 (make-field-set-accessors+mutators 
  record-descriptor-unique-fields
  record-descriptor-set-unique-fields!))

