
(define-record-type <record-set>
  (make-record-set descriptor members)
  record-set?
  (descriptor record-set-descriptor)
  (members record-set-members))
