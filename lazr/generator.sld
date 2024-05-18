;;;;> Generator utilities.

(define-library (lazr generator)
  (export
   gregexp-remove
   make-read-line-generator
   generator-display/lines)

  (import
   (scheme base)
   (scheme file)
   (scheme read)
   (scheme case-lambda)
   (scheme regex)
   (scheme generator))
 
  (begin

   ;;;> gregexp-remove (regexp? rx) (generator? gen)
   ;;;>
   ;;;> Remove strings that match the regexp `rx` from the string generator `gen`.
   (define (gregexp-remove rx gen)
     (lambda () 
       (let loop ((item (gen)))
         (cond ((eof-object? item) (eof-object))
               ((regexp-matches? rx item) (loop (gen)))
               (else item)))))

   ;;;> make-read-line-generator [(port? p)]
   ;;;>
   ;;;> Create a generator that reads lines from the given port, or the current
   ;;;> input port if not specified.
   (define make-read-line-generator
     (case-lambda
       (()
        (make-read-line-generator (current-input-port)))
       ((port)
        (lambda () (read-line port)))))

   ;;;> generator-display/lines (generator? gen) (output-port? port)
   ;;;>
   ;;;> Display each value in the generator to the given port, each on a separate line
   (define (generator-display/lines gen port)
     (generator-for-each
      (lambda (item)
        (display item port)
        (newline port))
      gen))))

