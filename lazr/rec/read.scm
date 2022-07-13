;;;
;;; Read recutils files.
;;;

(define (read-records port)
  (map paragraph->record (port->paragraphs port)))

(define (paragraph->record paragraph)
  (apply rec (map line->field-pair paragraph)))

(define (line->field-pair line)
  (let ((name+value (map textual->string (textual-split line ": "))))
    (cons (car name+value)
          (textual->string (textual-join (cdr name+value) ": ")))))

