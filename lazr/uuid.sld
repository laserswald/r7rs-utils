;;;;
;;;;
;;;;

(define-library (lazr uuid)

  (export 
   bytevector->uuid
   uuid=?
   uuid-v4
   uuid-value
   uuid-version
   uuid-variant
   parse-uuid
   nil-uuid
   nil-uuid?
   hex->bytevector
   uuid-comparator
   uuid->string)

  (import (scheme base)
          (scheme write)
          (scheme regex)
          (scheme comparator)
          (scheme bitwise)
          (srfi 27))

  (begin 
    (define-record-type <uuid>
      (%make-uuid data)
      uuid?
      (data uuid-value))

    (define bytevector-comparator
      (make-vector-comparator
        (make-comparator exact-integer? = < number-hash)
        bytevector?
        bytevector-length
        bytevector-u8-ref))

    (define uuid-comparator
      (make-comparator
       uuid?
       (lambda (a b)
         (=? bytevector-comparator (uuid-value a) (uuid-value b)))
       (lambda (a b)
         (<? bytevector-comparator (uuid-value a) (uuid-value b)))
       (lambda (x)
         (comparator-hash bytevector-comparator (uuid-value x)))))

    (define (uuid=? . uuids)
      (apply =? uuid-comparator uuids))

    (define-syntax expect-uuid
      (syntax-rules ()
        ((expect-uuid obj)
         (unless (uuid? obj) (error "expected uuid, got " obj)))))
    
    (define (bytevector->uuid bv)
      (unless (and (bytevector? bv)
                   (= (bytevector-length bv) 16))
        (error "can't create uuid from value: " bv))
      (%make-uuid bv))
    
    (define (random-bytevector len)
      (let ((bv (make-bytevector len)))
        (do ((i 0 (+ i 1)))
            ((>= i (bytevector-length bv))
             bv)
          (bytevector-u8-set! bv i (random-integer 256)))))

    (define (uuid-v4)
      (let ((random-bv (random-bytevector 16)))
        (bytevector-u8-set! random-bv 6 (bit-field-replace
                                         (bytevector-u8-ref random-bv 6)
                                         #b0100
                                         4 9))
        (bytevector->uuid random-bv)))
    
    (define (uuid-version uuid)
      (expect-uuid uuid)
      (arithmetic-shift (bytevector-u8-ref (uuid-value uuid) 6) -4))
    
    (define (uuid-variant? obj)
      (member obj '(invalid rfc4122 reserved microsoft future)))

    (define (uuid-variant uuid)
      (expect-uuid uuid)
      (let ((variant-nibble (arithmetic-shift (bytevector-u8-ref (uuid-value uuid) 8)
                                              -4)))
        (cond ((and (< 7 variant-nibble 12)) 
               'rfc4122)
              ((or (= variant-nibble 14) (= variant-nibble 15)) 
               'reserved)
              ((and (< 11 variant-nibble 14))
               'microsoft)
              (else 'invalid))))

    (define nil-uuid
      (bytevector->uuid (make-bytevector 16 0)))

    (define (nil-uuid? obj)
      (and (uuid? obj)
           (equal? (make-bytevector 16 0)
                   (uuid-value obj))))

    (define (hex->bytevector hx)
      (let ((bv (make-bytevector (ceiling (/ (string-length hx) 2)))))
        (do ((sidx 0 (+ sidx 2))
             (bidx 0 (+ bidx 1)))
            ((>= bidx (bytevector-length bv)) bv)
          (bytevector-u8-set! bv bidx
                              (string->number 
                               (substring hx sidx (+ sidx 2))
                               16)))))

    (define (bytevector->hex bv)
      (let loop ((hex-string "")
                 (idx 0))
        (cond ((>= idx (bytevector-length bv)) hex-string)
              (else
               (loop 
                (string-append hex-string
                               (number->string (bytevector-u8-ref bv idx) 16))
                (+ idx 1))))))

    (define (parse-uuid s)
      (define (components->uuid tl tm thv cl nd)
        (bytevector->uuid 
         (bytevector-append
          (hex->bytevector tl)
          (hex->bytevector tm)
          (hex->bytevector thv)
          (hex->bytevector cl)
          (hex->bytevector nd))))
      (let* ((uuid-regex 
              '(seq ($ (exactly 8 hex-digit)) "-"
                    ($ (exactly 4 hex-digit)) "-"
                    ($ (exactly 4 hex-digit)) "-"
                    ($ (exactly 4 hex-digit)) "-"
                    ($ (exactly 12 hex-digit))))
             (match (regexp-matches uuid-regex s)))
        (if match
            (components->uuid 
             (regexp-match-submatch match 1)
             (regexp-match-submatch match 2)
             (regexp-match-submatch match 3)
             (regexp-match-submatch match 4)
             (regexp-match-submatch match 5))
            (error "Invalid UUID: " s))))

    (define (uuid->string uuid)
      (expect-uuid uuid)
      (string-append
       (bytevector->hex (bytevector-copy (uuid-value uuid) 0 4))
       "-"
       (bytevector->hex (bytevector-copy (uuid-value uuid) 4 6))
       "-"
       (bytevector->hex (bytevector-copy (uuid-value uuid) 6 8))
       "-"
       (bytevector->hex (bytevector-copy (uuid-value uuid) 8 10))
       "-"
       (bytevector->hex (bytevector-copy (uuid-value uuid) 10))))

    ))

