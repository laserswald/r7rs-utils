;;;
;;; Support for recutils-based databases.
;;;
(define-library (lazr rec)
  (export 
   rec
   rec-ref
   rec-adjoin
   rec-fields

   read-records
   write-records
   write-record)

  (import (scheme base)
          (scheme file)
          (scheme read)
          (scheme write)
          (scheme load)
          
          (scheme list)
          (scheme text)
          (scheme set)
          (scheme hash-table)
          (scheme comparator)

          (lazr paragraph)
          (lazr assert)
          (lazr port)
          (lazr delegate))
  
  (include "rec/base.scm")
  (include "rec/record-descriptor.scm")
  (include "rec/record-set.scm")
  (include "rec/read.scm")
  (include "rec/write.scm"))

