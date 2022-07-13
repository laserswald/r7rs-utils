
;; Return true if this isn't false.
;; Allows you to get #t from normal objects and #f from false.
(define (truthy? obj)
  (not (not obj)))

