
(import (scheme base)
        (scheme load)
        (scheme list)
        (scheme show)
        (lazr test)
        (lazr protocol)
        (srfi 78))

(define-syntax pretty-expand
  (syntax-rules ()
    [(_ . expression)
     (show #t (pretty (macroexpand (quote expression))))]))
     

;; A test cache type. This is a linear-update version that should return
;; the modified item.
(define-protocol <cache>
  cache
  cache?

  ;; Check if these operations are for the correct cache type.
  (type? (cache-type? cb x)
         cache-type?-impl)

  ;; Insert a new key and value into the cache.
  (insert (cache-insert cb cache key object)
          cache-insert-impl)

  ;; Look up a cache item for this key. Raise an exception
  ;; if the cache doesn't have the key.
  (lookup (cache-lookup cb cache key)
          cache-lookup-impl)

  ;; Does this cache have this key?
  (has? (cache-has? cb cache key)
        cache-has?-impl))

(define pair-cache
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
   (cache type? insert lookup has?)))

(define (check-behavior-types)
  (define pc (cons #f #f))

  (check (cache? pair-cache) => #t)
  (check (cache-type? pair-cache pc) => #t)

  (set! pc (cache-insert pair-cache pc 'hello 'world))
  (check (cache-has? pair-cache pc 'hello) => #t)
  (check (cache-lookup pair-cache pc 'hello) => 'world)

  (set! pc (cache-insert pair-cache pc 'goodbye 'world))
  (check (cache-has? pair-cache pc 'hello) => #f)
  (check-exception (cache-lookup pair-cache pc 'hello) error-object?))
    
