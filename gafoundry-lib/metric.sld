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

(define-library (gafoundry-lib metric)

  (export gaspec->metrics)

  (import (scheme base)
          (only (srfi 1)
                delete-duplicates! drop-right
                every filter last first second
                list-index map! proper-list?)
          (gafoundry-lib cut)
          (gafoundry-lib combinators)
          (gafoundry-lib eager-comprehension)
          (gafoundry-lib congruence-diagonalization)
          (gafoundry-lib matrix-inversion)
          (gafoundry-lib uc-string)
          (gafoundry-lib array))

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

    (define (gaspec->metrics gaspec)
      (let* ((vec-names (gaspec->basis-vector-names gaspec))
             (n (length vec-names))
             (vn->i (vec-name->index vec-names))
             (entry* ((~>* gaspec)
                       cadr
                       (cut filter (cut car-eq? <> 'metric) <>)))
             (name* ((~>* entry*)
                     (cut map cdr <>)
                     (cut map (cut append <> '((name "default"))) <>)
                     (cut map! (cut assq 'name <>) <>)
                     (cut map! cadr <>)
                     (cut map! ->normalized-nfc <>)
                     (cut delete-duplicates! <> uc-string=?)))
             (metric* (list-ec (:list name name*)
                        (let ((M (make-array 1 n 1 n))
                              (sp* (collect-sp entry* name)))
                          (array-fill! M 0)
                          ((populate-metric! vn->i) M sp*)
                          `(,name ,M)))))
                          
        ;;(vn->i 'e1)))
        (map (lambda (p) `(,(uc-string->string (first p))
                           ,(array->rows (second p))))
             metric*)))
        ;;(collect-sp entry* (string->uc-string "default"))))
        ;;(map uc-string->string name*)))
        ;;(map uc-string->string vec-names)))

    ))
