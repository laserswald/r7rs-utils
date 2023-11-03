
(define-library (lazr paragraph)
  (export read-word
          lines->paragraphs
          paragraph->words
          port->paragraphs)

  (import 
   (scheme base)
   (scheme case-lambda)
   (scheme list)
   (scheme char)

   (lazr port))

  ;; Ensure we have string splitting SOMEHOW
  (cond-expand
   ((library (srfi 152))
    (import (only (srfi 152) string-split)))
   ((library (srfi 130))
    (import (only (srfi 130) string-split)))
   ((library (scheme text))
    (import (only (scheme text) textual-split))
    (define (string-split s d)
      (map textual->string (textual-split s d)))))

  (begin

   (define (lines->paragraphs lines)
     (let loop ((lines lines)
                (current-paragraph '())
                (paragraphs '()))
       (cond ((null? lines)
              (reverse (cons current-paragraph paragraphs)))
             ((equal? "" (car lines))
              (loop (cdr lines)
                    '()
                    (cons current-paragraph paragraphs)))
             (else
              (loop (cdr lines)
                    (append current-paragraph (list (car lines)))
                    paragraphs)))))

   (define (paragraph->words paragraph)
     (fold (lambda (line words)
             (append (string-split line " ") words))
           '()
           paragraph))

   (define (port->paragraphs port)
     (lines->paragraphs (port->lines port)))
   
   ))

