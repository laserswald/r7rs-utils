;;;; (lazr notify) : send notifications using notify-send
(define-library (lazr notify)
  (import (scheme base)
          (chibi process)) 
  (export send-critical
          send-notification) 
  (begin

    (define (send-notification title text urgency)
      (system "notify-send" "-u" urgency title text))

    (define (send-critical title text)
      (send-notification title text "critical"))))

