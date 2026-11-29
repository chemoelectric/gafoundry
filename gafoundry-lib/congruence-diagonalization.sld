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
          (gafoundry-lib array))

  (begin

    (define (check-input-matrix A)
      (let-values (((m n) (array-dimension A))
                   ((i0 j0) (array-offset A)))
        (unless (and (= m n) (= i0 1) (= j0 1))
          (error "expected a square array with offsets 1"
                 `(array-dimension (,m ,n))
                 `(array-offset (,i0 ,j0))))
        (do ((i 1 (+ i 1)))
            ((= i (+ m 1)))
          (do ((j i (+ j 1)))
              ((= j (+ n 1)))
            (let ((element1 (array-ref A i j))
                  (element2 (array-ref A j i)))
              (unless (rational? element1)
                (error "expected rational elements" element1))
              (unless (rational? element2)
                (error "expected rational elements" element2))
              (unless (= element1 element2)
                (error "expected a symmetric matrix"
                       `((,i ,j) element1)
                       `((,j ,i) element2))))))))

    (define (make-identity-matrix n)
      (let ((I (make-array 1 n 1 n)))
        (do ((i 1 (+ i 1)))
            ((= i (+ n 1)))
          (do ((j 1 (+ j 1)))
              ((= j (+ n 1)))
            (array-set! I i j (if (= i j) 1 0))))
        I))

    (define (congruence-diagonalization A)
      ;;
      ;; Diagonalize symmetric matrix A whose elements belong to the
      ;; rational numbers ℚ. Use congruence transformations.
      ;;
      ;; ------------------------------------------------------------
      ;;
      ;; Given square symmetric matrix A with elements in ℚ, the
      ;; rational numbers.
      ;;
      ;; Returns two values, D and Pᵗ, both square matrices with the
      ;; same dimensions as A and with elements in ℚ. D is diagonal.
      ;; The following is true if exact arithmetic is used:
      ;;
      ;;   D = PᵗAP
      ;;
      (check-input-matrix A)
      (let-values (((m n) (array-dimension A)))
        (let* ((I (make-identity-matrix n))
               ;;
               ;; Make an augmented matrix M from A and I.
               ;;
               (M (make-dual-array A I 1 1))
               ;;
               (m*rowk (make-array 1 1 1 (+ n n)))
               (m*colk (make-array 1 n 1 1))
               (early-exit? #f))

          (define (handle-nonzero-diagonal k)
            (do ((i (+ k 1) (+ i 1)))
                ((= i (+ n 1)))
              (let ((m (/ (array-ref A i k) (array-ref A k k))))
                (do ((j 1 (+ j 1)))
                    ((= j (+ n n 1)))
                  (array-set! m*rowk 1 j (* m (dual-array-ref M k j))))
                (do ((i 1 (+ i 1)))
                    ((= i (+ n 1)))
                  (array-set! m*colk i 1 (* m (array-ref A i k))))
                (do ((i (+ k 1) (+ i 1)))
                    ((= i (+ n 1)))
                  (do ((j 1 (+ j 1)))
                      ((= j (+ n n 1)))
                    (dual-array-set!
                     M i j (- (dual-array-ref M i j)
                              (array-ref m*rowk 1 j)))))
                (do ((j (+ k 1) (+ j 1)))
                    ((= j (+ n 1)))
                  (do ((i 1 (+ i 1)))
                      ((= i (+ n 1)))
                    (array-set!
                     A i j (- (array-ref A i j)
                              (array-ref m*colk i 1))))))))

          (define (handle-zero-diagonal k)
            (let loop ((j (+ k 1)))
              (cond
                ((= j (+ n 1))
                 (let loop1 ((i k))
                   (if (= i (+ n 1))
                     ;; The remaining entries are all zero.
                     (set! early-exit? #t)
                     (let loop2 ((j (+ i 1)))
                       (cond
                         ((= j (+ n 1))
                          (loop1 (+ i 1)))
                         ((not (zero? (array-ref A i j)))
                          (handle-off-diagonal-pivot i j k))
                         (else
                          (loop2 (+ j 1))))))))
                ((not (zero? (array-ref A j j)))
                 (swap-rows k j)
                 (swap-cols k j)
                 (handle-nonzero-diagonal k))
                (else
                 (loop (+ j 1))))))

          (define (handle-off-diagonal-pivot i j k)
            (do ((r 1 (+ r 1)))
                ((= r (+ n n 1)))
              (dual-array-set! M i r (+ (dual-array-ref M i r)
                                        (dual-array-ref M j r))))
            (do ((r 1 (+ r 1)))
                ((= r (+ n 1)))
              (array-set! A r i (+ (array-ref A r i)
                                   (array-ref A r j))))
            (swap-rows k i)
            (swap-cols k i)
            (handle-nonzero-diagonal k))

          (define (swap-rows k i)
            (do ((j 1 (+ j 1)))
                ((= j (+ n 1)))
              (let ((tmp (dual-array-ref M k j)))
                (dual-array-set! M k j (dual-array-ref M i j))
                (dual-array-set! M i j tmp))))

          (define (swap-cols k j)
            (do ((i 1 (+ i 1)))
                ((= i (+ n 1)))
              (let ((tmp (array-ref A i k)))
                (array-set! A i k (array-ref A i j))
                (array-set! A i j tmp))))

          (do ((k 1 (+ k 1)))
              ((or early-exit? (= k (+ n 1))))
            (if (zero? (array-ref A k k))
              (handle-zero-diagonal k)
              (handle-nonzero-diagonal k)))
          ;;
          ;; Despite the names of the variables, the return values are
          ;; D and Pᵗ, respectively.
          ;;
          (values A I))))

    ))
