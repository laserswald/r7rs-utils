
;; Return true if this isn't false.
;; Allows you to get #t from normal objects and #f from false.
(define (truthy? obj)
  (not (not obj)))

;; (dict-set-all! dto? dict? . dto? dict? ...)
(define (dict-set-all! result-dto result-dict . dto+dicts)
  (let loop ((dto+dicts dto+dicts))
    (if (null? dto+dicts)
      result-dict
      (let ((dto (car dto+dicts))
            (dict (cadr dto+dicts))
            (rest (cddr dto+dicts)))
        (dict-for-each dto
                       (lambda (key value)
                         (dict-set! result-dto result-dict key value))
                       dict)
        (loop rest)))))


(define-record-type <collective>
  (make-collective type? size empty?)
  collective?
  (type? collective-type-predicate)
  (size  collective-size-procedure)
  (empty? collective-empty-predicate))

(define-record-type (<membership-collective> <collective>)
  (make-membership-collective type? size empty? contains?)
  membership-collective?
  (contains? membership-contains-predicate))

(define-record-type (<sequence> <membership>)
  (make-iterator type? empty? first rest)
  sequencer?
  (first sequencer-first-function)
  (rest  sequencer-rest-function))

(define (sequence? sequencer obj)
  ((sequencer-type-test-predicate sequencer) obj))

(define (sequence-empty? sequencer obj)
  (unless (sequence? sequencer obj)
          (error "not a sequence"))
  ((sequencer-empty-predicate sequencer) obj))

(define (sequence-for-each sequencer proc obj)
  (unless (sequence? sequencer obj)
          (error "not a sequence"))
  (let ((first (sequencer-first-function sequencer))
        (rest (sequencer-rest-function sequencer))
        (empty? (sequencer-empty-predicate sequencer)))
    (let loop ((seq obj))
      (unless (empty? sequencer seq)
        (proc (first seq))
        (loop (rest seq))))))

(define list-sequencer (make-sequencer list? car cdr null?))

(define (indexer->sequencer indexer)

  (define-record-type <cursor>
    (make-cursor indexable position)
    cursor?
    (indexable cursor-indexable)
    (position cursor-position))

  (define (valid-sequencer? obj)
    (or ((indexable? indexer obj))
        (cursor? obj)))

  (define (empty? obj)
    (cond 
     ((indexable? indexer obj)
      (= (indexer-length indexer v) 0))
     ((cursor? v)
      (= (indexer-length (cursor-indexable obj))))))
  
  (define (first obj)
    (cond 
     ((indexable? indexer v)
      (indexer-ref indexer obj 0))
     ((vector-cursor? v)
      (vector-ref (vector-cursor-vector v)
                  (vector-cursor-position v)))))

  (define (vector-rest v)
    (cond
     ((vector? v)
      (make-vector-cursor vec 1))
     ((vector-cursor? v)
      (make-vector-cursor 
       (vector-cursor-vector v)
       (+ (vector-cursor-position v) 1)))))

  (make-sequencer vector-sequenceable?
                  vector-first
                  vector-rest
                  vector-empty?))

(define vector-sequencer
  (begin))

(define-record-type <indexer>
  (make-indexer type? ref len)
  indexer?
  (type? indexer-type-predicate)
  (ref   indexer-ref-procedure)
  (len   indexer-length-procedure))

(define-record-type <mutable-indexer>
  (make-mutable-indexer immutable-indexer set-index!))

(define list-indexer (make-indexer list? list-ref length))
(define vector-indexer (make-indexer vector? vector-ref vector-length))
(define string-indexer (make-indexer string? string-ref string-length))
(define bytevector-indexer (make-indexer bytevector? bytevector-u8-ref bytevector-length))

(define (central-value indexer obj)
  (indexer-ref indexer obj
               (ceiling (/ (indexer-length indexer obj) 2))))

(define (sort-indexed! comparator indexer obj)
  ())

(define (sort-sequential!))
