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
  ;;--------------------------------------------------------------------

  (export blade-product)

  (import (scheme base)
          (srfi 151)) ;; (scheme bitwise)

  (begin

    (define (canonical-swap-sign a b)
      (let loop ((mask (arithmetic-shift a -1))
                 (swaps 0))
        (if (zero? mask)
          (if (even? swaps) 1 -1)
          (loop (arithmetic-shift mask -1)
                (+ swaps (bit-count (bitwise-and mask b)))))))

    (define (blade-product a b diag-metric)
      (let* ((sign (canonical-swap-sign a b))
             (shared (bitwise-and a b))
             (res-blade (bitwise-xor a b))
             (n (vector-length diag-metric)))
        (let loop ((i 0)
                   (coeff sign))
          (cond ((or (<= n i) (zero? coeff))
                 (values coeff (if (zero? coeff) 0 res-blade)))
                ((bit-set? i shared)
                 (loop (+ i 1) (* coeff (vector-ref diag-metric i))))
                (else
                 (loop (+ i 1) coeff))))))

    ))
