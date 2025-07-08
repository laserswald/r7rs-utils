;;;;
;;;;
;;;;

(define-library (lazr uuid)

  (export bytevector->uuid uuid=? uuid-v4 uuid-value uuid-version uuid-variant
          parse-uuid
          nil-uuid nil-uuid?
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
    ;;;> A representation of a Univerally Unique Identifier.
    ;;;>
    ;;;> UUIDs are often used to identify program or real-life entities in a way that is generally not
    ;;;> going to clash with any other UUID, even those generated outside of the control of the current program.
    ;;;>
    ;;;> The chances of clashes are non-zero, but extremely low: in order to have a 50% chance of
    ;;;> generating clashing identifiers, one would need to generate 1,000,000,000 identifiers per second for 86 years.
    (define-record-type <uuid>
      ;;> Unsafely make a UUID. Used in the constructors below.
      (%make-uuid data)

      ;;> Is this datum a UUID?
      uuid?

      ;;> The bytevector representation of a UUID.
      (data uuid-value))

    ;;;> Attempt to convert the given value into a UUID.
    ;;;>
    ;;;> Throws an error if it cannot be done.
    (define (uuid value)
      (cond ((uuid? value)       value)
            ((bytevector? value) (bytevector->uuid value))
            ((string? value)     (parse-uuid value))
            (else
             (error "uuid: don't know how to convert value into uuid" value))))

    (define bytevector-comparator
      (make-vector-comparator
        (make-comparator exact-integer? = < number-hash)
        bytevector?
        bytevector-length
        bytevector-u8-ref))

    ;;;> Comparator for UUIDs.
    ;;;>
    ;;;> Useful for properly ordering UUIDs in efficient data structures.
    (define uuid-comparator
      (make-comparator
       ;; This comparator only accepts UUIDs.
       uuid?

       ;; Two UUIDs are equal when their bytes are equal.
       (lambda (a b)
         (=? bytevector-comparator (uuid-value a) (uuid-value b)))

       ;; A UUID is considered "less" than another UUID if it's underlying bytevector is 
       ;; less than the other UUID. This is only really useful if the UUIDs are keys in
       ;; some sort of search tree.
       (lambda (a b)
         (<? bytevector-comparator (uuid-value a) (uuid-value b)))

       ;; A UUID's hash value is the same as it's underlying bytevector's hash value.
       ;; This doesn't cause clashes; any bytevectors should not compare to UUIDs
       ;; when using this comparator.
       (lambda (x)
         (comparator-hash bytevector-comparator (uuid-value x)))))

    ;;;> Are the uuids given equal?
    (define (uuid=? . uuids)
      (apply =? uuid-comparator uuids))

    ;;;> Throw an error unless the given item is a UUID.
    (define-syntax expect-uuid
      (syntax-rules ()
        ((expect-uuid obj)
         (unless (uuid? obj) (error "expected uuid, got " obj)))))
    
    ;;;> Convert a bytevector of the correct length into a UUID.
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

    ;;;> Generate a random UUID v4.
    ;;;>
    ;;;> UUIDv4 is entirely random EXCEPT that 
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

    ;;;> hex->bytevector (string? hx) -> bytevector?
    ;;;>
    ;;;> Converts a hexadecimal-encoded string into a bytevector.
    ;;;> The bytevector's length is the same as the length of the string.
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
       (bytevector->hex (bytevector-copy (uuid-value uuid) 10))))))

