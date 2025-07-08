
(define-library (compat socket test)

  (export run-tests)

  (import (scheme base)
          (scheme write)
          (compat socket)
          (chibi test))

  (begin
   (define (run-tests)
     (test-begin "sockets")
     (let ((socket
     (show #t service ai-family ai-socktype proto)
     (display (socket? (make-server-socket 5555)))
     (test-end))))
