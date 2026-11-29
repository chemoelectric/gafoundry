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

(define-library (gafoundry-lib rational-congruence-diagonalize)

  (export rational-congruence-diagonalize)

  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 1) iota proper-list?))

  (begin

    (define (->list obj)
      (cond ((vector? obj) (vector->list obj))
            ((proper-list? obj) obj)
            (else
             (error "I do not know how to convert this to a list"
                    obj))))

    (define (->vector obj)
      (cond ((vector? obj) obj)
            ((proper-list? obj) (list->vector obj))
            (else
             (error "I do not know how to convert this to a vector"
                    obj))))

    (define rational-congruence-diagonalize
      (case-lambda
        ((G) (rational-congruence-diagonalize G 'list))
        ((G output-format)
         (let*-values
             (((G) (->vector (map ->vector G)))
              ((P D)
               (rational-congruence-diagonalize-vectors-input G)))
           (case output-format
             ((list) (values (map ->list (->list P)) D))
             ((vector) (values P (->vector D)))
             (else (error "expected 'list or 'vector"
                          output-format)))))))

    (define (rational-congruence-diagonalize-vectors-input G)
      ;;
      ;; Given symmetric matrix G over ℚ. This procedure returns
      ;; (values P D) where
      ;;
      ;;    P is invertible over ℚ
      ;;
      ;;    D is a list of diagonal entries
      ;;
      ;;    PGP' = diag(D)
      ;;
      ;; Row i of P gives orthogonal basis vector
      ;;
      ;;    eᵢ' = ∑ⱼ Pᵢⱼ eⱼ
      ;;
      (let* ((n (vector-length G))
             (transform (list->vector
                         (map (lambda (i)
                                (let ((row (make-vector n 0)))
                                  (vector-set! row i 1)
                                  row))
                              (iota n)))))

        (define (swap-rows-and-cols! i j)
          (unless (= i j)
            (let ((tmp-m (vector-ref G i))
                  (tmp-t (vector-ref transform i)))
              (vector-set! G i (vector-ref G j))
              (vector-set! G j tmp-m)
              (vector-set! transform i (vector-ref transform j))
              (vector-set! transform j tmp-t))
            (do ((r 0 (+ r 1)))
                ((= r n))
              (let ((tmp (vector-ref (vector-ref G r) i)))
                (vector-set! (vector-ref G r) i
                             (vector-ref (vector-ref G r) j))
                (vector-set! (vector-ref G r) j tmp)))))

        (define (add-row-and-col! src dst factor)
          ;;
          ;; Applies congruence step:
          ;;
          ;;    Row[dst] += factor*Row[src]
          ;;    Col[dst] += factor*Col[src]
          ;;
          (do ((c 0 (+ c 1)))
              ((= c n))
            (vector-set! (vector-ref G dst) c
                         (+ (vector-ref (vector-ref G dst) c)
                            (* factor (vector-ref
                                       (vector-ref G src)
                                       c))))
            (vector-set! (vector-ref transform dst) c
                         (+ (vector-ref (vector-ref transform dst) c)
                            (* factor (vector-ref
                                       (vector-ref transform src)
                                       c)))))
          (do ((r 0 (+ r 1)))
              ((= r n))
            (vector-set! (vector-ref G r) dst
                         (+ (vector-ref (vector-ref G r) dst)
                            (* factor (vector-ref
                                       (vector-ref G r)
                                       src))))))

        (let loop ((k 0))
          (unless (= k n)
            (let ((piv (vector-ref (vector-ref G k) k)))
              (cond
                ((not (zero? piv))
                 (do ((i (+ k 1) (+ i 1)))
                     ((= i n))
                   (let ((val (vector-ref (vector-ref G i) k)))
                     (unless (zero? val)
                       (add-row-and-col! k i (- (/ val piv))))))
                 (loop (+ k 1)))
                (else
                 (let find-diag ((i (+ k 1)))
                   (cond
                     ((not (= i n))
                      (if (not (zero? (vector-ref
                                       (vector-ref G i)
                                       i)))
                        (begin
                          (swap-rows-and-cols! k i)
                          (loop k))
                        (find-diag (+ i 1))))
                     (else
                      (let find-off ((i (+ k 1)))
                        (if (not (= i n))
                          (let ((val (vector-ref
                                      (vector-ref G i)
                                      k)))
                            (if (not (zero? val))
                              (begin
                                (add-row-and-col! i k 1)
                                (loop k))
                              (find-off (+ i 1))))
                          (loop n)))))))))))

        (values transform
                (map (lambda (i)
                       (vector-ref (vector-ref G i) i))
                     (iota n)))))

    ))
