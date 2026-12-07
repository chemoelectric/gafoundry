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

(define-library (gafoundry-lib ga-fundamentals)

  (export grade-max

          gaspec->basis-vectors+metrics

          basis-vectors?
          basis-vectors->list
          basis-vector->index
          index->basis-vector

          metric?
          metric-name
          metric-diagonal?
          metric-euclidean?
          metric-matrix
          metric-diagonal-matrix
          metric-transformation
          metric-transformation-inverse

          blade->sign+bits
          blade->sign
          blade->bits
          bits->blade)

  (import (scheme base)
          (scheme case-lambda)
          (scheme write);;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
          (only (srfi 1)
                delete-duplicates
                delete-duplicates! drop-right
                every filter last first second
                list-index map! not-pair? proper-list?)
          (srfi 143)
          (srfi 152)
          (gafoundry-lib cut)
          (gafoundry-lib combinators)
          (gafoundry-lib eager-comprehension)
          (gafoundry-lib congruence-diagonalization)
          (gafoundry-lib matrix-inversion)
          (gafoundry-lib blade-product)
          (gafoundry-lib notation)
          (gafoundry-lib uc-string)
          (gafoundry-lib array)
          (gafoundry-lib define-record-factory)
          (gafoundry-lib parameters))

  (begin

    
(define (->uc-string obj)
  (cond
    ((uc-string? obj) obj)
    ((string? obj) (string->uc-string obj))
    ((symbol? obj) (symbol->uc-string obj))
    ((number? obj) (number->uc-string obj))
    (else
     (error "->uc-string: object type not implemented" obj))))

(define (->uc-string-list obj)
  (map ->uc-string
       (cond ((proper-list? obj)
              obj)
             ((vector? obj)
              (vector->list obj))
             (else
              (error "->uc-string-list: \
                      object type not implemented" obj)))))

(define (->normalized-nfc obj)
  (uc-string-normalize-nfc (->uc-string obj)))

(define (->normalized-nfc-list obj)
  (map uc-string-normalize-nfc (->uc-string-list obj)))



    (define (car-eq? pair x)
      (eq? (car pair) x))

    (define (put!-procedure lst)
      (let ((p lst))
        (lambda (entry)
          (set-cdr! p (list entry))
          (set! p (cdr p)))))

    (define (grade-max)
      ;; Leave out the sign bit. This leaves plenty of bits. Fixnums
      ;; are more than adequate.
      (- fx-width 1))

    (define (check-gaspec gaspec)
      (unless (and (pair? gaspec)
                   (eq? (car gaspec) 'gaspec)
                   (pair? (cdr gaspec))
                   (null? (cddr gaspec))
                   (proper-list? (cadr gaspec))
                   (every (lambda (x)
                            (and (pair? x)
                                 (symbol? (car x))
                                 (proper-list? x)))
                          (cadr gaspec)))
        (error "the gaspec is not properly formed")))

    (define (gaspec->basis-vector-names gaspec)
      (check-gaspec gaspec)
      ((~>* gaspec)
       cadr
       (cut assq 'basis-vector-names <>)
       cadr
       ->normalized-nfc-list))

    (define (collect-sp metric-entry* metric-name)
      (let ((entry*
             ((~>* metric-entry*)
              (cut map cdr <>)
              (cut map (cut append <> '((name "default"))) <>))))
        (append-ec (:list entry entry*)
          (if ((~>* entry)
               (cut assq 'name <>)
               cadr
               ->normalized-nfc
               (cut uc-string=? <> metric-name)))
          (list-ec (:list subentry entry)
            (if (car-eq? subentry 'sp))
            subentry))))

    (define (vec-name->index basis-vector-names)
      (lambda (name)
        ((and~>* name)
         ->normalized-nfc
         (lambda (nm)
           (list-index (cut uc-string=? nm <>) basis-vector-names))
         (cut + <> 1))))

    (define (populate-metric! vec-name->i)
      (lambda (M sp*)
        (do-ec (:list sp sp*)
          (begin
            (unless (and (car-eq? sp 'sp)
                         (<= 3 (length sp))
                         (every (lambda (x)
                                  (and (proper-list? x)
                                       (= (length x) 2)))
                                (drop-right (cdr sp) 1)))
              (error "sp entries of metric seem badly formed" sp))
            (let* ((pairs (drop-right (cdr sp) 1))
                   (value (last sp))
                   (value (if (or (string? value) (uc-string? value))
                            (uc-string->number (->normalized-nfc value))
                            value)))
              (unless (rational? value)
                (error "not a rational number" (last sp)))
              (set! value (exact value))
              (set! pairs
                (list-ec (:list pair pairs)
                  (let ((left (vec-name->i (first pair)))
                        (right (vec-name->i (second pair))))
                    (unless (and left right)
                      (error "not basis vector names" pair))
                    `(,left ,right))))
              (do-ec (:list pair pairs)
                (let ((i (first pair))
                      (j (second pair)))
                  (array-set! M i j value)
                  (array-set! M j i value))))))))

    (define (diagonal? M)
      (let-values (((m n) (array-dimension M)))
        (unless (= m n)
          (raise 'internal-error))
        (call/cc
         (lambda (cc)
           (do-ec (nested (:range i 1 (+ n 1))
                          (:range j 1 (+ n 1)))
             (if (not (= i j)))
             (unless (zero? (array-ref M i j))
               (cc #f)))
           #t))))

    (define (euclidean? M)
      (let-values (((m n) (array-dimension M)))
        (unless (= m n)
          (raise 'internal-error))
        (call/cc
         (lambda (cc)
           (do-ec (nested (:range i 1 (+ n 1))
                          (:range j 1 (+ n 1)))
             (unless (= (if (= i j) 1 0)
                        (array-ref M i j))
               (cc #f)))
           #t))))

    (define (make-identity-matrix n)
      (let ((A (make-array 1 n 1 n)))
        (do-ec (nested (:range i 1 (+ n 1))
                       (:range j 1 (+ n 1)))
          (array-set! A i j (if (= i j) 1 0)))
        A))

    (define-record-factory <basis-vectors>
      ;;
      (predicate> basis-vectors?)
      ;;
      (constructor>
       make-basis-vectors
       (lambda (construct)
         (lambda (obj)
           (let ((lst (->normalized-nfc-list obj)))
             (construct lst)))))
      ;;
      (getter> 1 %basis-vectors-list) )

    (define (basis-vectors->list basis)
      (list-copy (%basis-vectors-list basis)))

    (define (basis-vector->index basis)
      (vec-name->index (%basis-vectors-list basis)))

    (define (index->basis-vector basis)
      (lambda (i)
        (and (positive? i)
             (let ((lst (%basis-vectors-list basis)))
               (and (<= (length lst) i)
                    (list-ref lst (- i 1)))))))

    (define-record-factory <metric>

      (predicate> metric?)

      (constructor>
       make-metric
       (lambda (construct)
         (lambda (name M)
           (let-values (((_m n) (array-dimension M))
                        ((name) (->normalized-nfc name))
                        ((diag?) (diagonal? M))
                        ((eucl?) (euclidean? M)))
             (if diag?
               (construct name diag? eucl? M M
                          (make-identity-matrix n)
                          (make-identity-matrix n))
               (let*-values (((D P) (congruence-diagonalization M))
                             ((Pinv) (matrix-inversion P)))
                 (unless Pinv
                   (error "metric cannot be diagonalized invertibly"
                          (uc-string->string name)))
                 (construct name diag? eucl? M D P Pinv)))))))

      (getter> 1 metric-name)
      (getter> 2 metric-diagonal?)
      (getter> 3 metric-euclidean?)
      (getter> 4 metric-matrix)
      (getter> 5 metric-diagonal-matrix)
      (getter> 6 metric-transformation)
      (getter> 7 metric-transformation-inverse) )

    (define (gaspec->basis-vectors+metrics gaspec)
      (let* ((vec-names (gaspec->basis-vector-names gaspec))
             (n (length vec-names))
             (vn->i (vec-name->index vec-names))
             (entry* ((~>* gaspec)
                      cadr
                      (cut filter (cut car-eq? <> 'metric) <>)))
             (entry* (if (not-pair? entry*)
                       ;; If there are no metrics specified, construct
                       ;; an euclidean metric.
                       `((metric
                          (sp
                           ,@(list-ec (:range i 0 n)
                               `(,(list-ref vec-names i)
                                 ,(list-ref vec-names i)))
                           "1")))
                       entry*))
             (name* ((~>* entry*)
                     (cut map cdr <>)
                     (cut map (cut append <> '((name "default"))) <>)
                     (cut map! (cut assq 'name <>) <>)
                     (cut map! cadr <>)
                     (cut map! ->normalized-nfc <>)
                     (cut delete-duplicates! <> uc-string=?)))
             (metrics (list-ec (:list name name*)
                        (let ((M (make-array 1 n 1 n))
                              (sp* (collect-sp entry* name)))
                          (array-fill! M 0)
                          ((populate-metric! vn->i) M sp*)
                          (make-metric name M)))))
        (values (make-basis-vectors vec-names) metrics)))

    (define (blade->sign+bits blade)
      ;;
      ;; (blade->sign+bits '(e1 e3))
      ;;
      ;; Assumes (current-basis-vectors) is set.
      ;;
      (let* ((vec-names ((~>* (current-basis-vectors))
                         basis-vectors->list))
             (diag-metric (make-vector (length vec-names) 1)))
        (unless (<= (length vec-names) (grade-max))
          (error "vector space dimension too large"
                 `(,(length vec-names) > ,(grade-max))
                 vec-names))
        (cond
          ((eq? blade 'scalar)
           (values 1 #b0))
          ((list? blade)
           (cond
             ((zero? (length blade))
              (values 1 #b0))
             (else
              (let ((blade (map ->normalized-nfc blade)))
                (unless
                    (= (length blade)
                       (length (delete-duplicates blade uc-string=?)))
                  (error "duplicate vector in basis blade"
                         (map uc-string->string blade)))
                (let* ((wedge (blade-product diag-metric))
                       (vec->bit (vector->bit vec-names))
                       (sign 1)
                       (bits (vec->bit (car blade))))
                  (do-ec (:list vec (cdr blade))
                    (let-values (((s b) (wedge bits (vec->bit vec))))
                      (set! sign (* sign s))
                      (set! bits b)))
                  (values sign bits))))))
          ((vector? blade)
           (blade->sign+bits (vector->list blade)))
          ((fixnum? blade)
           (blade->sign+bits (bits->blade-list blade)))
          ((or (symbol? blade)
               (string? blade)
               (uc-string? blade))
           (blade->sign+bits
            ((parse-blade ((~>* (current-basis-vectors))
                           basis-vectors->list))
             (->uc-string blade))))
          (else
           (error "blade->sign+bits: cannot handle this type" blade)))))

    (define (blade->sign blade)
      (call-with-values (lambda () (blade->sign+bits blade))
        (lambda (sign _) sign)))

    (define (blade->bits blade)
      (call-with-values (lambda () (blade->sign+bits blade))
        (lambda (_ bits) bits)))

    (define (vector->bit basis-vector-names)
      (lambda (str)
        (let* ((str (->uc-string str))
               (i (list-index (lambda (entry)
                                (uc-string=? entry str))
                              basis-vector-names)))
          (unless i
            (error "basis vector not found" (uc-string->string str)))
          (fxarithmetic-shift-left 1 i))))

    (define bits->blade
      (case-lambda
        ((bits) (bits->blade-list bits))
        ((bits symb)
         (case symb
           ((list) (bits->blade-list bits))
           ((notation) (bits->blade-notation bits))
           (else (error "bits->blade: unrecognized argument" symb))))))

    (define (bits->blade-list bits)
      ;;
      ;; (bits->blade #b01011)
      ;;
      ;; Assumes (current-basis-vectors) is set.
      ;;
      (let* ((vec-names ((~>* (current-basis-vectors))
                         basis-vectors->list
                         list->vector))
             (blade (list #f))
             (put! (put!-procedure blade)))
        (let loop ((bits bits)
                   (i 0))
          (if (zero? bits)
            (if (null? (cdr blade))
              'scalar
              (cdr blade))
            (begin
              (when (fxbit-set? 0 bits)
                (put! (uc-string->symbol (vector-ref vec-names i))))
              (loop (fxarithmetic-shift-right bits 1) (+ i 1)))))))

    (define (bits->blade-notation bits)
      (let ((blade (bits->blade-list bits)))
        (if (eq? blade 'scalar)
          "scalar"
          (string-join (map symbol->string blade) "^"))))

    ))
