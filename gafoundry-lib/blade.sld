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

(define-library (gafoundry-lib blade)

  (export grade-max
          current-basis-vectors
          blade->sign+bits
          blade->sign
          blade->bits
          bits->blade
          bits->blade-notation)

  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 1)
                every delete-duplicates
                list-index proper-list?)
          (srfi 143)
          (srfi 152)
          (gafoundry-lib match)
          (gafoundry-lib eager-comprehension)
          (gafoundry-lib notation)
          (gafoundry-lib blade-product)
          (gafoundry-lib uc-string))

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



    (define (put!-procedure lst)
      (let ((p lst))
        (lambda (entry)
          (set-cdr! p (list entry))
          (set! p (cdr p)))))

    (define (grade-max)
      ;; Leave out the sign bit. This leaves plenty of bits. Fixnums
      ;; are more than adequate.
      (- fx-width 1))

    (define current-basis-vectors
      (make-parameter #f))

    (define (vector->bit basis-vector-names)
      (lambda (str)
        (let* ((str (->uc-string str))
               (i (list-index (lambda (entry)
                                (uc-string=? entry str))
                              basis-vector-names)))
          (unless i
            (error "basis vector not found" (uc-string->string str)))
          (fxarithmetic-shift-left 1 i))))

    (define (blade->sign blade)
      (call-with-values (lambda () (blade->sign+bits blade))
        (lambda (sign _) sign)))

    (define (blade->bits blade)
      (call-with-values (lambda () (blade->sign+bits blade))
        (lambda (_ bits) bits)))

    (define (blade->sign+bits blade)
      ;;
      ;; (blade->sign+bits '(e1 e3))
      ;;
      ;; Assumes (current-basis-vectors) is set.
      ;;
      (let* ((vec-names (->uc-string-list (current-basis-vectors)))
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
             ((not (every uc-string? blade))
              (blade->sign+bits (map ->uc-string blade)))
             (else
              (unless (= (length blade)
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
                (values sign bits)))))
          ((vector? blade)
           (blade->sign+bits (vector->list blade)))
          ((fixnum? blade)
           (blade->sign+bits (bits->blade blade)))
          ((or (symbol? blade)
               (string? blade)
               (uc-string? blade))
           (blade->sign+bits
            ((parse-blade (current-basis-vectors))
             (->uc-string blade))))
          (else
           (error "blade->sign+bits: cannot handle this type" blade)))))

    (define (bits->blade bits)
      ;;
      ;; (bits->blade #b01011)
      ;;
      ;; Assumes (current-basis-vectors) is set.
      ;;
      (let* ((vec-names (->uc-string-list (current-basis-vectors)))
             (vec-names (list->vector vec-names))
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
      (let ((blade (bits->blade bits)))
        (if (eq? blade 'scalar)
          "scalar"
          (string-join (map symbol->string blade) "^"))))

    ))
