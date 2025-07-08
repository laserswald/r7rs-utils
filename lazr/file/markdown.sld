(define-library (lazr markdown)
  (export
   markdown-section
   markdown-section?
   markdown-section-header
   markdown-section-body

   read-markdown-headers
   markdown-complete-tasks-rx
   markdown-incomplete-task-rx)

  (import
   (scheme base)
   (scheme file)
   (scheme write)
   (scheme char)
   (scheme regex)
   (scheme show))

  (begin
   
   (define-record-type <markdown-section>
     (markdown-section header body)
     markdown-section?
     (header markdown-section-header)
     (body markdown-section-body))

   (define (atx-header? s)
     (regexp-matches? (rx bos 
                          (repeated 1 6 "#") 
                          space 
                          (* nonl) 
                          eos)
                      s))
   
   (define (setext-header-divider? s)
     (regexp-matches? (rx bos (repeated (or "=" "-")) eos) 
                      s))

   ;; Divides the text incoming from the port into markdown-sections.
   (define (read-markdown-headers port)
     (let loop ((sections '())
                (header '())
                (section-in-progress '())
                (line (read-line port)))
       (cond
        ((eof-object? line)
         (reverse (cons (markdown-section header (reverse section-in-progress)) 
                        sections)))
   
        ((atx-header? line)
         (loop (cons (markdown-section header (reverse section-in-progress)) 
                     sections)
               (list line)
               '()
               (read-line port)))
   
        ((setext-header-divider? line)
         (show #t "Found setext header divider")
         ;; We need to pop the last line we got in this section to be the title
         (let* ((header-lines (list (car section-in-progress) line)))
           (loop (cons (markdown-section header (reverse (cdr section-in-progress))) sections)
                 header-lines
                 '()
                 (read-line port))))
   
        (else 
         (loop sections
               header
               (cons line section-in-progress)
             (read-line port))))))

   (define markdown-complete-tasks-rx
     (rx (: (* space) "- [x]" (* any) eol)))

   (define markdown-incomplete-task-rx
     (rx (: (* space) "- [ ]" (* any) eol)))))
