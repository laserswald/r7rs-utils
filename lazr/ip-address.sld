
(define-library (lazr ip-address)
  (export ip-address?

          ipv4-address?
          ipv4-address
          ipv4-address->bytevector
          ipv4-address->string
          string->ipv4-address
          ipv4-broadcast
          
          ipv4-prefix

          ipv6-address?)

  (import (scheme base)
          (scheme show)
          (scheme bytevector)
          (scheme text))

  (begin
   
   ;;; General operations on IP addresses.

   ;;; Is the object an IP address?
   (define (ip-address? obj)
     (or (ipv4-address? obj) 
         (ipv6-address? obj)))

   (define (format-ip-address ip)
     (cond ((ipv4-address? ip)
            (format-ipv4-address ip))
           ((ipv6-address? ip)
            (format-ipv6-address ip))))

   ;;; Represents an IP version 4 address.
   (define-record-type <ipv4-address>
     (%ipv4-address bytes)
     ipv4-address?
     (bytes ipv4-address->bytevector))
   
   (define (ipv4-address a b c d)
     (%ipv4-address (bytevector a b c d)))
   
   (define (string->ipv4-address s)
     (apply ipv4-address (map string->number (textual-split s "."))))

   (define (ipv4-address->string ip)
     (let ((bytes (ipv4-address->bytevector ip)))
       (textual-join (map number->string (bytevector->u8-list bytes))
                     "." 'infix)))

   (define ipv4-broadcast
     (ipv4-address 0 0 0 0))

   (define-record-type <ipv4-prefix>
     (%ipv4-prefix base size)
     ipv4-prefix
     (base ipv4-prefix-base)
     (size ipv4-prefix-size))
   
   (define (ipv4-prefix base size)
     (unless (ipv4-address? base)
             (error "ipv4-prefix: expected ipv4-address, but got" base))
     (unless (and (integer? size)
                  (positive? size)
                  (<= size 32))
             (error "ipv4-prefix: expected valid size, but got" size))
     (%ipv4-prefix base size))

   (define-record-type <ipv6-address>
     (%ipv6-address bytes)
     ipv6-address?
     (bytes ipv6-address->bytevector))

   (define (ipv6-address->string ip6)
     (let ((bytes (ipv6-address->bytevector)))
       ()))
   
   )
  
  (cond-expand

   (gauche
    (import (gauche base)
            (scheme write))
    (begin
     (define-method write-object ((ip <ipv4-address>) port)
       (display (ipv4-address->string ip) port))))

   ))
