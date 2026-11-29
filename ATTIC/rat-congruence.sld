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

(define-library (rat-congruence)
  (export rational-congruence-diagonalize)
  (import (scheme base)
          (scheme list))
  (begin
    (define (rational-congruence-diagonalize G)
      ;; Given symmetric matrix G over Q, returns (values P D)
      ;; where P is invertible over Q, D is a list of diagonal entries,
      ;; and P * G * P^T = diag(D).
      ;; Row i of P gives orthogonal basis vector e'_i = sum_j P_{i,j} e_j.
      (let* ((n (length G))
             (mat (list->vector (map list->vector G)))
             (transform (list->vector
                         (map (lambda (i)
                                (let ((row (make-vector n 0)))
                                  (vector-set! row i 1)
                                  row))
                              (iota n)))))
        (define (swap-rows-and-cols! i j)
          (unless (= i j)
            (let ((tmp-m (vector-ref mat i))
                  (tmp-t (vector-ref transform i)))
              (vector-set! mat i (vector-ref mat j))
              (vector-set! mat j tmp-m)
              (vector-set! transform i (vector-ref transform j))
              (vector-set! transform j tmp-t))
            (do ((r 0 (+ r 1))) ((>= r n))
              (let ((tmp (vector-ref (vector-ref mat r) i)))
                (vector-set! (vector-ref mat r) i (vector-ref (vector-ref mat r) j))
                (vector-set! (vector-ref mat r) j tmp)))))

        (define (add-row-and-col! src dst factor)
          ;; Applies congruence step: Row[dst] += factor*Row[src], Col[dst] += factor*Col[src]
          (do ((c 0 (+ c 1))) ((>= c n))
            (vector-set! (vector-ref mat dst) c
                         (+ (vector-ref (vector-ref mat dst) c)
                            (* factor (vector-ref (vector-ref mat src) c))))
            (vector-set! (vector-ref transform dst) c
                         (+ (vector-ref (vector-ref transform dst) c)
                            (* factor (vector-ref (vector-ref transform src) c)))))
          (do ((r 0 (+ r 1))) ((>= r n))
            (vector-set! (vector-ref mat r) dst
                         (+ (vector-ref (vector-ref mat r) dst)
                            (* factor (vector-ref (vector-ref mat r) src))))))

        (let loop ((k 0))
          (when (< k n)
            (let ((piv (vector-ref (vector-ref mat k) k)))
              (cond
                ((not (zero? piv))
                 (do ((i (+ k 1) (+ i 1))) ((>= i n))
                   (let ((val (vector-ref (vector-ref mat i) k)))
                     (unless (zero? val)
                       (add-row-and-col! k i (- (/ val piv))))))
                 (loop (+ k 1)))
                (else
                 (let find-diag ((i (+ k 1)))
                   (cond
                     ((< i n)
                      (if (not (zero? (vector-ref (vector-ref mat i) i)))
                        (begin (swap-rows-and-cols! k i) (loop k))
                        (find-diag (+ i 1))))
                     (else
                      (let find-off ((i (+ k 1)))
                        (if (< i n)
                          (let ((val (vector-ref (vector-ref mat i) k)))
                            (if (not (zero? val))
                              (begin (add-row-and-col! i k 1) (loop k))
                              (find-off (+ i 1))))
                          (loop n)))))))))))

        (values (map vector->list (vector->list transform))
                (map (lambda (i) (vector-ref (vector-ref mat i) i)) (iota n)))))))
