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

(define-library (gafoundry-lib array)

  ;;
  ;; Very simple arrays.
  ;;

  (export array?
          make-array
          array-dimension
          array-offset
          array-ref
          array-set!
          array-fill!
          array-copy
          array-transpose
          array-product
          rows->array
          array->rows
          columns->array
          array->columns)

  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 1) proper-list?)
          (gafoundry-lib eager-comprehension)
          (gafoundry-lib define-record-factory)
          (gafoundry-lib parameters))

  (begin

    (define (->vectors obj)
      (cond ((proper-list? obj)
             (->vectors (list->vector obj)))
            ((vector? obj)
             (vector-map ->vectors obj))
            (else obj)))

    (define-record-factory <array>

      (predicate> array?)

      (constructor>
       make-array
       (lambda (construct)
         (lambda (i0 i1 j0 j1)
           (unless (and (exact-integer? i0) (exact-integer? i1)
                        (exact-integer? j0) (exact-integer? j1)
                        (<= i0 i1) (<= j0 j1))
             (error "array dimensions must be positive exact integers"
                    i0 i1 j0 j1))
           (let ((m (- i1 i0 -1))
                 (n (- j1 j0 -1)))
             (construct (make-vector (* m n) +nan.0) i0 m j0 n)))))

      (getter> 1 get-vec)
      (getter> 2 get-i0)
      (getter> 3 get-m)
      (getter> 4 get-j0)
      (getter> 5 get-n) )

    (define (array-dimension a)
      (values (get-m a) (get-n a)))

    (define (array-offset a)
      (values (get-i0 a) (get-j0 a)))

    (define (array-ref a i j)
      (let ((i (- i (get-i0 a)))
            (j (- j (get-j0 a))))
        ;; Column-major order.
        (vector-ref (get-vec a) (+ i (* j (get-m a))))))

    (define (array-set! a i j x)
      (let ((i (- i (get-i0 a)))
            (j (- j (get-j0 a))))
        ;; Column-major order.
        (vector-set! (get-vec a) (+ i (* j (get-m a))) x)))

    (define (array-fill! a value)
      (let-values (((i0 j0) (array-offset a))
                   ((m n) (array-dimension a)))
        (let ((i1 (+ i0 m -1))
              (j1 (+ j0 n -1)))
          (do-ec (nested (:range i i0 (+ i1 1))
                         (:range j j0 (+ j1 1)))
            (array-set! a i j value)))))

    (define (array-copy a)
      (let-values (((i0 j0) (array-offset a))
                   ((m n) (array-dimension a)))
        (let* ((i1 (+ i0 m -1))
               (j1 (+ j0 n -1))
               (b (make-array i0 i1 j0 j1)))
          (do-ec (nested (:range i i0 (+ i1 1))
                         (:range j j0 (+ j1 1)))
            (array-set! b i j (array-ref a i j)))
          b)))

    (define (array-transpose a)
      ;;
      ;; Return a transpose with the offsets transposed as well.
      ;;
      (let-values (((i0 j0) (array-offset a))
                   ((m n) (array-dimension a)))
        (let* ((i1 (+ i0 m -1))
               (j1 (+ j0 n -1))
               (b (make-array j0 j1 i0 i1)))
          (do-ec (nested (:range i i0 (+ i1 1))
                         (:range j j0 (+ j1 1)))
            (array-set! b j i (array-ref a i j)))
          b)))

    (define array-product
      (case-lambda
        ((a b)
         (let-values (((i0a j0a) (array-offset a))
                      ((ma na) (array-dimension a))
                      ((i0b j0b) (array-offset b))
                      ((mb nb) (array-dimension b)))
           (unless (and (= j0a i0b) (= na mb))
             (error "arrays not conformable for multiplication"
                    `(left ,j0a ,na ,a)
                    `(right ,i0b ,mb ,b)))
           (let* ((i1a (+ i0a ma -1))
                  (j1a (+ j0a na -1))
                  (i1b (+ i0b mb -1))
                  (j1b (+ j0b nb -1))
                  (c (make-array i0a i1a j0b j1b))
                  (sum #f)
                  (plus (current-addition-operation))
                  (times (current-multiplication-operation)))
             (do-ec (nested (:range i i0a (+ i1a 1))
                            (:range j j0b (+ j1b 1)))
               (begin
                 (set! sum 0)
                 (do-ec (:range k i0b (+ i1b 1))
                   (set! sum (plus sum (times (array-ref a i k)
                                              (array-ref b k j)))))
                 (array-set! c i j sum)))
             c)))
        ((a) a)
        ((a b . c*)
         (let ((ab (array-product a b)))
           (apply array-product (cons ab c*))))))

    (define rows->array
      (case-lambda
        ((rows) (rows->array rows 1 1))
        ((rows i0 j0)
         (let* ((rows (->vectors rows))
                (m (vector-length rows))
                (n (vector-length (vector-ref rows 0)))
                (i1 (+ i0 m -1))
                (j1 (+ j0 n -1))
                (a (make-array i0 i1 j0 j1)))
           (do-ec (nested (:range i 0 m)
                          (:range j 0 n))
             (array-set! a (+ i0 i) (+ j0 j)
                         (vector-ref (vector-ref rows i) j)))
           a))))

    (define columns->array
      (case-lambda
        ((columns) (columns->array columns 1 1))
        ((columns i0 j0)
         (let* ((columns (->vectors columns))
                (n (vector-length columns))
                (m (vector-length (vector-ref columns 0)))
                (i1 (+ i0 m -1))
                (j1 (+ j0 n -1))
                (a (make-array i0 i1 j0 j1)))
           (do-ec (nested (:range i 0 m)
                          (:range j 0 n))
             (array-set! a (+ i0 i) (+ j0 j)
                         (vector-ref (vector-ref columns j) i)))
           a))))

    (define array->rows
      (case-lambda
        ((a) (array->rows a 'list))
        ((a object-type)
         (let-values (((i0 j0) (array-offset a))
                      ((m n) (array-dimension a)))
           (case object-type
             ((list)
              (let ((lst '()))
                (do-ec (:range i (+ i0 m -1) (- i0 1) -1)
                  (let ((lst1 '()))
                    (do-ec (:range j (+ j0 n -1) (- j0 1) -1)
                      (set! lst1 (cons (array-ref a i j) lst1)))
                    (set! lst (cons lst1 lst))))
                lst))
             ((vector)
              (let ((vec (make-vector m)))
                (do-ec (:range i 0 m)
                  (let ((v (make-vector n)))
                    (vector-set! vec i v)
                    (do-ec (:range j 0 n)
                      (vector-set!
                       v j (array-ref a (+ i0 i) (+ j0 j))))))
                vec))
             (else
              (error "array->rows: argument not recognized"
                     object-type)))))))

    (define array->columns
      (case-lambda
        ((a) (array->columns a 'list))
        ((a object-type)
         (let-values (((i0 j0) (array-offset a))
                      ((m n) (array-dimension a)))
           (case object-type
             ((list)
              (let ((lst '()))
                (do-ec (:range j (+ j0 n -1) (- j0 1) -1)
                  (let ((lst1 '()))
                    (do-ec (:range i (+ i0 m -1) (- i0 1) -1)
                      (set! lst1 (cons (array-ref a i j) lst1)))
                    (set! lst (cons lst1 lst))))
                lst))
             ((vector)
              (let ((vec (make-vector n)))
                (do-ec (:range j 0 n)
                  (let ((v (make-vector m)))
                    (vector-set! vec j v)
                    (do-ec (:range i 0 m)
                      (vector-set!
                       v i (array-ref a (+ i0 i) (+ j0 j))))))
                vec))
             (else
              (error "array->columns: argument not recognized"
                     object-type)))))))

    ))
