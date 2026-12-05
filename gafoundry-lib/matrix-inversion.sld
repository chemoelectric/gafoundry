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

(define-library (gafoundry-lib matrix-inversion)

  (export matrix-inversion)

  (import (scheme base)
          (gafoundry-lib eager-comprehension)
          (gafoundry-lib array))

  (begin

    (define (check-input-matrix A)
      (let-values (((m n) (array-dimension A))
                   ((i0 j0) (array-offset A)))
        (unless (and (= m n) (= i0 1) (= j0 1))
          (error "expected a square array with offsets 1"
                 `(array-dimension (,m ,n))
                 `(array-offset (,i0 ,j0))))
        (do-ec (nested (:range i 1 (+ m 1))
                       (:range j 1 (+ n 1)))
          (let ((element1 (array-ref A i j))
                (element2 (array-ref A j i)))
            (unless (and (exact? element1) (rational? element1))
              (error "expected exact rational elements"
                     element1))
            (unless (and (exact? element2) (rational? element2))
              (error "expected exact rational elements"
                     element2))))))

    (define (matrix-inversion A)
      ;;
      ;; Given square matrix A with elements in ℚ, the rational
      ;; numbers, represented as exact numbers.
      ;;
      ;; Returns the inverse of A, or #f if A be singular.
      ;;
      (check-input-matrix A)
      (let*-values (((work) (array-copy A))
                    ((_m n) (array-dimension work))
                    ((inv) (make-array 1 n 1 n)))

        (define (set-identity M)
          (do-ec (nested (:range r 1 (+ n 1))
                         (:range c 1 (+ n 1)))
            (array-set! M r c (if (= r c) 1 0))))

        (define (swap-rows M r1 r2)
          (unless (= r1 r2)
            (do-ec (:range c 1 (+ n 1))
              (let ((temp (array-ref M r1 c)))
                (array-set! M r1 c (array-ref M r2 c))
                (array-set! M r2 c temp)))))

        (define (find-nonzero-row work start)
          (let loop ((r start))
            (cond ((= r (+ n 1)) #f)
                  ((zero? (array-ref work r start))
                   (loop (+ r 1)))
                  (else r))))

        (define (scale-row M r factor)
          (do-ec (:range c 1 (+ n 1))
            (array-set! M r c (/ (array-ref M r c) factor))))

        (define (eliminate-column work inv piv-r)
          (do-ec (:range r 1 (+ n 1))
            (unless (or (= r piv-r)
                        (zero? (array-ref work r piv-r)))
              (let ((factor (array-ref work r piv-r)))
                (do-ec (:range c 1 (+ n 1))
                  (begin
                    (array-set! work r c
                                (- (array-ref work r c)
                                   (* factor
                                      (array-ref work piv-r c))))
                    (array-set! inv r c
                                (- (array-ref inv r c)
                                   (* factor
                                      (array-ref inv piv-r c))))))))))

        (set-identity inv)
        (let loop ((col 1))
          (cond
            ((= col (+ n 1))
             ;;
             ;; The solution is found.
             ;;
             inv)

            ((find-nonzero-row work col) =>
             (lambda (piv-r)
               (swap-rows work col piv-r)
               (swap-rows inv col piv-r)
               (let ((piv (array-ref work col col)))
                 (scale-row work col piv)
                 (scale-row inv col piv))
               (eliminate-column work inv col)
               (loop (+ col 1))))

            (else
             ;;
             ;; The matrix is singular.
             ;;
             #f)))))

    ))
