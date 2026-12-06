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

(define-library (gafoundry-lib population-vector)

  (export population-vector?
          make-population-vector
          population-vector-size
          population-vector->string
          population-vector-set!
          population-vector-ref
          population-vector-count)

  (import (scheme base)
          (srfi 143)
          (gafoundry-lib eager-comprehension))
  (cond-expand
    ((library (scheme bytevector))
     (import (except (scheme bytevector)
                     bytevector-copy!)))
    ((library (rnrs bytevectors))
     (import (except (rnrs bytevectors)
                     bytevector-copy!)))
    (chicken (import (r6rs bytevectors)))
    (gambit
     ;; You can get the (r6rs bytevectors) implementation from Snow.
     ;; For instance:
     ;;
     ;;   snow-chibi install --implementations=gambit r6rs.bytevectors
     ;;
     (import (except (r6rs bytevectors)
                     bytevector-copy!))))

  (begin

    (cond-expand
      ((or little-endian x86_64 x86-64)
       (define-syntax endian
         (syntax-rules ()
           ((endian)
            'little))))
      (big-endian
       (define-syntax endian
         (syntax-rules ()
           ((endian)
            'big))))
      (else
       (define-syntax endian
         (syntax-rules ()
           ((endian)
            (native-endianness))))))

    (define-record-type <population-vector>
      (%make-population-vector bytevec size)
      population-vector?
      (bytevec %bytevec)
      (size population-vector-size))

    (define (make-population-vector size)
      (%make-population-vector
       (make-bytevector (fxand (+ size 31) (fxnot 31)) 0)
       size))

    (define (population-vector->string popvec)
      (let* ((size (population-vector-size popvec))
             (i (- size 1))
             (j (fxand (fxarithmetic-shift-right i 3)
                       (fxnot #b11)))
             (k (fxand i #b11111))
             (mask (fxarithmetic-shift-left 1 k))
             (bv (%bytevec popvec)))
        (string-append
         (let ((bits (bytevector-u32-ref bv j (endian))))
           (string-ec (:range u k -1 -1)
             (if (fxbit-set? u bits) #\x #\_)))
         (string-append-ec (:range w (- j 4) -4 -4)
           (let ((bits (bytevector-u32-ref bv w (endian))))
             (string-ec (:range u 31 -1 -1)
               (if (fxbit-set? u bits) #\x #\_)))))))

    (define (population-vector-set! popvec i bool)
      (let* ((j (fxand (fxarithmetic-shift-right i 3)
                       (fxnot #b11)))
             (k (fxand i #b11111))
             (mask (fxarithmetic-shift-left 1 k))
             (bv (%bytevec popvec))
             (bits (bytevector-u32-ref bv j (endian)))
             (new-bits
              (if bool
                (fxior bits mask)
                (fxand bits (fxnot mask)))))
        (bytevector-u32-set! bv j new-bits (endian))))

    (define (population-vector-ref popvec i)
      (let* ((j (fxand (fxarithmetic-shift-right i 3)
                       (fxnot #b11)))
             (k (fxand i #b11111))
             (bv (%bytevec popvec))
             (bits (bytevector-u32-ref bv j (endian))))
        (fxbit-set? k bits)))

    (define (population-vector-count popvec i)
      ;;
      ;; Returns the popvec[0..i] population count. The value of i may
      ;; be -1, in which case the return value is 0.
      ;;
      (if (fxnegative? i)
        (if (fx=? i -1)
          0
          (error "population-vector-count: out of range" i))
        (let* ((j (fxand (fxarithmetic-shift-right i 3)
                         (fxnot #b11)))
               (k (fxand i #b11111))
               (mask (fxarithmetic-shift-left 1 k))
               (mask (fxior mask (- mask 1)))
               (bv (%bytevec popvec))
               (bits (bytevector-u32-ref bv j (endian)))
               (count (fxbit-count (fxand bits mask))))
          (do-ec (:range w (- j 4) -4 -4)
            (let ((bits (bytevector-u32-ref bv w (endian))))
              (set! count (+ count (fxbit-count bits)))))
          count)))
    
    ))
