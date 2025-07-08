;;;;> A library for reading and writing b-encoded stuff.

(define-library (lazr bencode)

  (export bencode-generator
          bencode-fold
          bencode-read
          
          bencode-accumulator
          bencode-write

          bencode-error?
          bencode-error-reason)
  
  (import (scheme base)
          (scheme read)
          (scheme write)
          (scheme mapping)
          (scheme generator)
          (scheme list))
  
  (begin
   (define (alist-compacted alist equal)
     (fold (lambda (k acc)
             (alist-cons k (assoc k alist equal) acc))
           '()
           (alist-keys alist)))

   (define-record-type <bencode-error>
     (make-bencode-error reason)
     bencode-error?
     (reason bencode-error-reason))

   ;;;> Convert a bytevector into bencode.
   (define (bytevector->bencode bv)
     (string-append 
      (number->string (bytevector-length bv) ":" (utf8->string bv))))

   ;;;> Convert an exact-integer into bencode.
   (define (exact-integer->bencode i)
     (unless (exact-integer? i))
       
     (string-append "i" (number->string i) "e"))

   (define (list->bencode l)
     (string-append "l" (apply string-append (map bencode l)) "e"))

   (define (mapping->bencode dict)
     (string-append "d"
                    (mapping-fold (lambda (k v acc)
                                    (string-append acc 
                                                   (bencode k)
                                                   (bencode v)))
                                  ""
                                  dict)
                    "e"))

   ;;;; Take a Scheme object and render it into bencode, if possible.
   (define (bencode obj)
     (cond ((bytevector? obj) (bytevector->bencode obj))
           ((integer? obj)    (integer->bencode obj))
           ((list? obj)       (list->bencode obj))
           ((mapping? obj)    (mapping->bencode obj))
           ((symbol? obj)     (bencode (symbol->string obj)))
           ((string? obj)     (bencode (string->utf8 obj)))
           ((vector? obj)     (bencode (vector->list obj)))
           (else
            (error "bencode: cannot render object" obj))))

   (define (expect-char c port)
     (if (char=? c (peek-char port))
       (read-char port)
       (raise (make-bencode-error "expect-char: did not expect character" (peek-char port)))))

   (define (read-integer port)
     (let loop ((c (peek-char port))
                (chars '()))
       (if (char-numeric? c)
         (loop (read-char port)
               (cons c chars))
         (string->number (list->string (reverse chars))))))

   (define (read-bencode-string port)
     ;;; First, let's read the number...
     (let ((len (read-integer port)))
       (expect-char #\: port)
       (read-bytevector len port)))
   
   (define (read-bencode-integer port)
     (expect-char #\i port))
   
   (define (read-bencode-dict port))

   (define (read-bencode-list port))

   (define (bencode-generator port-or-generator))

   (define (read-bencode port)
     (let ((c (peek-char port)))
       (cond ((char-numeric? c)
              (read-bencode-string port))
             ((char=? #\i c)
              (read-bencode-integer port))
             ((char=? #\d c)
              (read-bencode-dict port))
             ((char=? #\l c)
              (read-bencode-list port))
             (else
              (error "Invalid character" c)))))))

