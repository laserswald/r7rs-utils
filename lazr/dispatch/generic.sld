;;;;
;;;; Copyright (c) 2022 Ben Davenport-Ray <me@lazr.space>
;;;;
;;;; Permission to use, copy, modify, and distribute this software for any
;;;; purpose with or without fee is hereby granted, provided that the above
;;;; copyright notice and this permission notice appear in all copies.
;;;;
;;;; THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
;;;; WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
;;;; MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
;;;; ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
;;;; WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
;;;; ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
;;;; OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
;;;;

;;;;
;;;; This library defines generic procedures with around the same functionality as
;;;; the generic procedures in Hanson and Sussman's Software Design for Flexibility.
;;;;

(define-library (lazr generic)

  (export 
   ;;; (define-generic (name . args) [default-procedure] [:dispatcher dispatcher])
   ;;;
   ;;; Define a generic procedure, with an optional
   define-generic

   ;;; (define-method (name . formals))
   ;;;
   ;;;
   define-method

   ;;; Returns true if the argument is a dispatcher.
   dispatcher?

   ;;; (make-dispatcher (procedure? recognizer) (procedure? add-method) (procedure? select-method))
   make-dispatcher
   dispatcher-add!
   dispatcher-select-method

   make-combining-dispatcher

   simple-dispatcher)
   

  (import (scheme base)

          (scheme list)
          (scheme comparator)
          (scheme hash-table)

          (lazr metadata))
  
  (include "generic/metadata.scm")
  (include "generic/registry.scm")
  
  ;; The dispatch-store interface.
  (include "generic/dispatch-store.scm")

  (include "generic/base.scm")

  ;; Last defined matching method is called.
  (include "generic/simple.scm")
  (include "generic/syntax.scm"))

