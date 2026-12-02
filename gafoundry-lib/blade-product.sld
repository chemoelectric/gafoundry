;; Copyright © 2026 Barry Schwartz
;;
;; Permission is hereby granted, free of charge, to any person
;; obtaining a copy of this software and associated documentation
;; files (the "Software"), to deal in the Software without
;; restriction, including without limitation the rights to use, copy,
;; modify, merge, publish, distribute, sublicense, and/or sell copies
;; of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions: The above
;; copyright notice and this permission notice shall be included in
;; all copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
;; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
;; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
;; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

(define-library (gafoundry-lib blade-product)

  ;;--------------------------------------------------------------------
  ;;
  ;; Computation of canonical blade signs and metric contractions for
  ;; bitmask-encoded blades.
  ;;
  ;; It is assumed the number of basis vectors is small enough that
  ;; SRFI-143 (scheme fixnum) can be used instead of SRFI-151 (scheme
  ;; bitwise).
  ;;
  ;;--------------------------------------------------------------------

  (export blade-product)

  (import (scheme base)
          (only (srfi 1) proper-list?)
          (srfi 143)
          (gafoundry-lib eager-comprehension)
          (gafoundry-lib array))

  (begin

    (define (->diag-vector obj)
      (cond
        ((vector? obj)
         obj)
        ((proper-list? obj)
         (list->vector obj))
        ((array? obj)
         (let-values (((m n) (array-dimension obj))
                      ((i0 j0) (array-offset obj)))
           (unless (and (= m n) (= i0 1) (= j0 1))
             (error "expected a square matrix with base index 1" obj))
           (vector-ec (:range i 1 (+ n 1))
             (array-ref obj i i))))
        (else
         (error "not recognized as a diagonal metric" obj))))

    (define (canonical-swap-sign a b)
      (let loop ((mask (fxarithmetic-shift-right a 1))
                 (swaps 0))
        (if (fxzero? mask)
          (if (fxeven? swaps) 1 -1)
          (loop (fxarithmetic-shift-right mask 1)
                (fx+ swaps (fxbit-count (fxand mask b)))))))

    (define (blade-product diag-metric)
      (lambda (a b)
        (let* ((sign (canonical-swap-sign a b))
               (shared (fxand a b))
               (res-blade (fxxor a b))
               (metric (->diag-vector diag-metric))
               (n (vector-length metric)))
          (let loop ((i 0)
                     (coeff sign))
            (cond ((or (<= n i) (zero? coeff))
                   (values coeff (if (zero? coeff) 0 res-blade)))
                  ((fxbit-set? i shared)
                   (loop (+ i 1) (* coeff (vector-ref metric i))))
                  (else
                   (loop (+ i 1) coeff)))))))

    ))
