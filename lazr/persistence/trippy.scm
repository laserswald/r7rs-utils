
(define *trippy-schema* 
  "CREATE TABLE triples (id integer primary-key autoincrement, subject text, predicate text, object text)")

(define (trippy-install-schema db)
  (sqlite3-query db *trippy-schema*))

(define (string-quotate s)
  (string-append "\"" s "\""))

(define (trippy-insert-triple subject predicate object)
  (sqlite3-query db 
   (string-append "INSERT INTO triples (subject, predicate, object) VALUES (" 
                  (string-join ", " (map string-quotate (list subject predicate object)))
                  ")")))

