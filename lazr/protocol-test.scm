
(import (scheme base)
        (scheme load)
        (scheme list)
        (scheme write)
        (scheme show)
        (lazr test)
        (lazr protocol)
        (srfi 78)
        (gauche base))

(define-syntax pretty-expand
  (syntax-rules ()
    [(_ expression)
     (show #t (pretty (macroexpand (quote expression))))]))

;; A test cache type. This is a linear-update version that should return
;; the modified item.
(define-protocol <cacher>
  make-cacher
  cacher?

  ;; Check if these operations are for the correct cache type.
  (type? (cacher-type? p x)
         cache-type?-impl)

  ;; Insert a new key and value into the cache.
  (insert (cacher-insert p c key object)
          cache-insert-impl)

  ;; Look up a cache item for this key. Raise an exception
  ;; if the cache doesn't have the key.
  (lookup (cacher-lookup p c key)
          cache-lookup-impl)

  ;; Does this cache have this key?
  (has? (cacher-has? p c key)
        cache-has?-impl))

(define pair-cacher
  (begin
    (define (type? cb p)
      (pair? p))
    (define (insert cb p k v)
      (cons k v))
    (define (lookup cb p k)
      (if (equal? (car p) k)
          (cdr p)
          (error "pair-cache: value not found" k)))
    (define (has? cb p k)
      (equal? (car p) k))
   (make-cacher type? insert lookup has?)))


(show #t (as-green "starting protocol test"))
(define pc (cons #f #f))

(check (cacher? pair-cacher) => #t)
(check (cacher-type? pair-cacher pc) => #t)

(set! pc (cacher-insert pair-cacher pc 'hello 'world))
(check (cacher-has? pair-cacher pc 'hello) => #t)
(check (cacher-lookup pair-cacher pc 'hello) => 'world)

(set! pc (cacher-insert pair-cacher pc 'goodbye 'world))
(check (cacher-has? pair-cacher pc 'hello) => #f)
(check-exception (cache-lookup pair-cacher pc 'hello) error-object?)

