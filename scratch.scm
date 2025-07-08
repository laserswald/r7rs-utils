
(define-record-type <message-provider>
    (make-provider id first-name middle-name last-name)
    message-provider
  (id provider-id)
  (first-name provider-first-name)
  (middle-name provider-middle-name)
  (last-name provider-last-name))

(define (pv1? obj)
  (and (segment? obj)
       (eqv? (segment-name obj) 'PV1)))

(define (field->provider field)
  (make-provider (field-ref field 0)
                 (field-ref field 1)
                 (field-ref field 2)
                 (field-ref field 3)))

(define-protocol <provider-segment> provider-segment?
  (provider))

(define (define-provider-field segment-recognizer field)
  (define-implementation <provider-segment> segment-recognizer
    ((lambda (segment)
       (field->provider (segment-ref segment field))))))

(define-provider-field pv1? 6)


