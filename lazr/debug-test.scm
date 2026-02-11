(import (scheme base)
        (srfi 78)
        (lazr test)
        (lazr debug))

(check (debugging-enabled?) => #f)
(with-debugging-enabled
  (check (debugging-enabled?) => #t))
(check (debugging-enabled?) => #f)

(check-exception 
 (parameterize ((debugging-enabled? 3))))

