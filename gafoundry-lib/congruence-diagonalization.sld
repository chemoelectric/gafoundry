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

(define-library (gafoundry-lib congruence-diagonalization)

  (export congruence-diagonalization)

  (import (scheme base)
          (only (srfi 1) list-index)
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
                     element2))
            (unless (= element1 element2)
              (error "expected a symmetric matrix"
                     `((,i ,j) element1)
                     `((,j ,i) element2)))))))

    (define (congruence-diagonalization A)
      ;;
      ;; Diagonalize symmetric matrix A whose elements belong to the
      ;; rational numbers ℚ. Use congruence transformations.
      ;;
      ;; ------------------------------------------------------------
      ;;
      ;; Given square symmetric matrix A with elements in ℚ, the
      ;; rational numbers, represented as exact numbers.
      ;;
      ;; Returns two values, D and P, both square matrices with the
      ;; same dimensions as A and with elements in ℚ. D is diagonal.
      ;; The following is true if exact arithmetic is used:
      ;;
      ;;   D = PᵗAP
      ;;
      (check-input-matrix A)
      (let*-values (((A) (array-copy A))
                    ((_m n) (array-dimension A))
                    ((P) (make-array 1 n 1 n)))

        (define (swap-rows r1 r2 M)
          (unless (= r1 r2)
            (do-ec (:range c 1 (+ n 1))
              (let ((tmp (array-ref M r1 c)))
                (array-set! M r1 c (array-ref M r2 c))
                (array-set! M r2 c tmp)))))

        (define (swap-cols c1 c2 M)
          (unless (= c1 c2)
            (do-ec (:range r 1 (+ n 1))
              (let ((tmp (array-ref M r c1)))
                (array-set! M r c1 (array-ref M r c2))
                (array-set! M r c2 tmp)))))

        (define (add-row-mult src dst factor M)
          (do-ec (:range c 1 (+ n 1))
            (array-set! M dst c (+ (array-ref M dst c)
                                   (* factor (array-ref M src c))))))

        (define (add-col-mult src dst factor M)
          (do-ec (:range r 1 (+ n 1))
            (array-set! M r dst (+ (array-ref M r dst)
                                   (* factor (array-ref M r src))))))

        (define (set-identity P)
          (do-ec (nested (:range i 1 (+ n 1))
                         (:range j 1 (+ n 1)))
            (array-set! P i j (if (= i j) 1 0))))

        (define (symmetric-swap i j A P)
          (swap-rows i j A)
          (swap-cols i j A)
          (swap-cols i j P))

        (define (find-diag-pivot A k)
          ;;
          ;; Finds the pivot of largest magnitude, to try to keep the
          ;; numbers small.
          ;;
          (let* ((lst (list-ec (:range i k (+ n 1))
                        (abs (array-ref A i i))))
                 (pivot-abs (max-ec (:list x lst) x)))
            (and (not (zero? pivot-abs))
                 (+ k (list-index (lambda (x) (= x pivot-abs)) lst)))))

        (define (eliminate-column k A P)
          (let ((neg-akk (- (array-ref A k k))))
            (do-ec (:range j (+ k 1) (+ n 1))
              (let ((ajk (array-ref A j k)))
                (unless (zero? ajk)
                  (let ((factor (/ ajk neg-akk)))
                    (add-row-mult k j factor A)
                    (add-col-mult k j factor A)
                    (add-col-mult k j factor P)))))))

        (define (find-off-diag-pivot-maxabs A k)
          (let loopi ((i k)
                      (maxabs 0))
            (cond
              ((= i n)
               maxabs)
              (else
               (let loopj ((j (+ i 1))
                           (maxabs maxabs))
                 (if (= j (+ n 1))
                   (loopi (+ i 1) maxabs)
                   (loopj (+ j 1)
                          (max maxabs
                               (abs (array-ref A i j))))))))))

        (define (find-off-diag-pivot A k)
          ;;
          ;; Finds the pivot of largest magnitude, to try to keep the
          ;; numbers small.
          ;;
          (let ((maxabs (find-off-diag-pivot-maxabs A k)))
            (if (zero? maxabs)
              (values #f #f) ;; There is no pivot. We are done.
              (let loopi ((i k))
                (when (= i n)
                  (raise 'internal-error))
                (let loopj ((j (+ i 1)))
                  (cond
                    ((= j (+ n 1))
                     (loopi (+ i 1)))
                    ((= (abs (array-ref A i j)) maxabs)
                     (values i j))
                    (else
                     (loopj (+ j 1)))))))))

        (define (prepare-off-diag-pivot k r-idx c-idx A P)
          (symmetric-swap k r-idx A P)
          (symmetric-swap (+ k 1) (if (= k c-idx) r-idx c-idx) A P)
          (add-row-mult (+ k 1) k 1 A)
          (add-col-mult (+ k 1) k 1 A)
          (add-col-mult (+ k 1) k 1 P))

        (define (diagonalize A P)
          (set-identity P)
          (let loop ((k 1))
            (unless (= k (+ n 1))
              (cond
                ((find-diag-pivot A k) =>
                 (lambda (piv)
                   (symmetric-swap k piv A P)
                   (eliminate-column k A P)
                   (loop (+ k 1))))
                (else
                 (let-values (((r-idx c-idx)
                               (find-off-diag-pivot A k)))
                   (cond
                     (r-idx
                      (prepare-off-diag-pivot k r-idx c-idx A P)
                      (loop k))
                     (else
                      (loop (+ n 1))))))))))

        (diagonalize A P)
        ;;
        ;; Despite the names of the variables, the return values are
        ;; D and P, respectively.
        ;;
        (values A P)))

    ))
