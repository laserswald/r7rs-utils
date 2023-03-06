
(define-library (lazr check)
  (export define/typed
          define-record-type/typed)
  (import (scheme base))
  (include "define-checked.scm"))
