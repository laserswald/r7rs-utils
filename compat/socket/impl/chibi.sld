
(define-library (compat socket impl chibi)
  (include-library-declarations "interface.scm")

  (import (scheme base)
          (scheme case-lambda)
          (scheme bitwise)
          (scheme show)
          (rename (chibi net)
            (socket %make-socket)
            (connect %socket-connect)
            (bind %socket-bind)
            (accept %socket-accept)
            (listen %socket-listen)))

  (begin
    (define *af-unspec* address-family/unspecified)
    (define *af-inet*   address-family/inet)
    (define *af-inet6*  address-family/inet6)

    (define *sock-stream* socket-type/stream)
    (define *sock-dgram*  socket-type/datagram)

    (define *ai-canonname*   ai/canonname)
    (define *ai-numerichost* ai/numeric-host)
    (define *ai-v4mapped*    8)
    (define *ai-all*         16)
    (define *ai-addrconfig*  32)

    (define *ipproto-ip*  ip-proto/ip)
    (define *ipproto-tcp* ip-proto/tcp)
    (define *ipproto-udp* ip-proto/udp)

    (define *shut-rd* '*shut-rd*)
    (define *shut-wr* '*shut-wr*)
    (define *shut-rdwr* '*shut-rdwr*)

    (define *msg-peek* '*msg-peek*)
    (define *msg-oob* socket-opt/oobinline)
    (define *msg-waitall* '*msg-waitall*)

    (define socket-merge-flags bitwise-ior)
    (define socket-purge-flags bitwise-xor)

    (define-record-type <compat-socket>
      (%make-compat-socket internal-socket service address-info flags input-port output-port)
      socket?
      (internal-socket compat-socket-internal-socket)
      (service socket-service)
      (address-info socket-address-info)
      (flags socket-flags)
      (input-port socket-input-port set-socket-input-port!)
      (output-port socket-output-port set-socket-input-port!))
   
   (define make-server-socket
     (case-lambda
      ((service)
       (make-server-socket service *af-inet* *sock-stream* *ipproto-ip*))

      ((service ai-family)
       (make-server-socket service ai-family *sock-stream* *ipproto-ip*))

      ((service ai-family ai-socktype)
       (make-server-socket service ai-family ai-socktype *ipproto-ip*))

      ((service ai-family ai-socktype proto)
       (let* ((addrinfo (make-address-info ai-family ai-socktype proto))
              (gotten-addrinfo (get-address-info "localhost" service addrinfo)))
         (%make-compat-socket (make-listener-socket gotten-addrinfo) 
                              service
                              gotten-addrinfo 
                              0
                              #f 
                              #f))))))

  (define (socket-accept))
  (include "base.scm"))
