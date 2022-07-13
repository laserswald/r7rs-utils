;;;; Battery library

(define-library (lazr battery)

  (import (scheme base)
          (scheme list)
          (scheme read)
          (scheme write)
          (scheme file)
          (chibi filesystem)
          (chibi pathname))

  (export get-batteries
          read-capacity
          is-charging?
          system-total-charge
          approximate-percentage
          system-is-charging?)

  (begin

   (define *linux-battery-dir* "/sys/class/power_supply")

   (define-record-type battery
     (%make-battery capacity-file status-file)
     battery?
     (capacity-file battery-capacity-file)
     (status-file battery-status-file))
   
   (define (make-battery dir)
     (%make-battery
      (open-input-file (string-append *linux-battery-dir* "/" dir "/capacity"))
      (open-input-file (string-append *linux-battery-dir* "/" dir "/status"))))

   (define (string-starts-with? str beg)
     (and (<= (string-length beg) (string-length str))
          (string=? (string-copy str 0 (string-length beg)) beg)))
   
   (define (is-battery-path? path)
     (string-starts-with? (path-strip-directory path) "BAT"))
   
   (define (get-batteries)
     (map make-battery
          (filter is-battery-path?
                  (directory-files *linux-battery-dir*))))
   
   (define (read-number port)
     (string->number (read-line port)))

   (define (read-capacity battery)
     (read-number (battery-capacity-file battery)))

   (define (read-charge-state battery)
     (read-line (battery-status-file battery)))

   (define (is-charging? battery)
     (let ((charge-state (read-charge-state battery)))
       (if (string? charge-state)
         (string-starts-with? charge-state "Charging")
         #f)))

   (define (approximate-percentage batteries)
     (if (= 0 (length batteries))
       0
       (/ (apply + (map read-capacity batteries))
          (length batteries))))
   
   (define (system-total-charge)
     (approximate-percentage (get-batteries)))
   
   (define (system-is-charging?)
     (any is-charging? (get-batteries)))))
   

