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

(define-library (gafoundry-lib notation)

  (export parse-metric-specification
          parse-blade
          parse-blades-without-values
          parse-blades-with-values)

  (import (scheme base)
          (only (srfi 1) proper-list?)
          (srfi 14)
          (gafoundry-lib uc-string)
          (gafoundry-lib snobol-match)
          (gafoundry-lib snobol-char-set))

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



    ;; PERIOD, DOT OPERATOR, or MIDDLE DOT.
    (define dot-characters ".\x22C5;\xB7;")

    ;; CIRCUMFLEX ACCENT, LOGICAL AND (wedge operator),
    ;; or FULLWIDTH CIRCUMFLEX ACCENT.
    (define wedge-characters "^\x2227;\xFF3E;")

    (define (put!-procedure lst)
      (let ((p lst))
        (lambda (entry)
          (set-cdr! p (list entry))
          (set! p (cdr p)))))

    (define (getvar key match-result)
      (and match-result
           (let ((p (assoc key (cdr match-result))))
             (and p (cdr p)))))

    (define (parse-metric-specification basis-vector-names)
      (lambda (str)
        (let* ((basis-vector-names
                (->uc-string-list basis-vector-names))
               (str^ (uc-string-append (->uc-string str)
                                       (uc-string #\null)))
               (lst (list #f))
               (put! (put!-procedure lst)))
          (let loop ()
            (cond
              ((snobol-match
                (p:seq
                 (p:maybe-many (p:span-char-set char-set:whitespace))
                 (p:assign-local
                  (apply p:alt (map p:lit basis-vector-names))
                  'left)
                 (p:maybe-many (p:span-char-set char-set:whitespace))
                 (p:any dot-characters)
                 (p:maybe-many (p:span-char-set char-set:whitespace))
                 (p:assign-local
                  (apply p:alt (map p:lit basis-vector-names))
                  'right)
                 (p:maybe-many (p:span-char-set char-set:whitespace))
                 (p:lit (uc-string #\=)))
                str^) =>
                (lambda (match-result)
                  (let ((left-vec (getvar 'left match-result))
                        (right-vec (getvar 'right match-result)))
                    (put! (list (uc-string->symbol left-vec)
                                (uc-string->symbol right-vec))))
                  (uc-string-resize! str^ (car match-result))
                  (loop)))))
          (unless (positive? (length (cdr lst)))
            (error "no metric entries in spec string" str))
          (let* ((match-result
                  (snobol-match
                   (p:seq
                    (p:maybe-many (p:span-char-set char-set:whitespace))
                    (p:assign-local
                     (p:many (p:notany (uc-string #\null)))
                     'value))
                   str^))
                 (value (uc-string-trim-right
                         (getvar 'value match-result))))
            (when (uc-string-any (lambda (ch) (char=? ch #\=)) value)
              (error "very unlikely metric value"
                     (uc-string->string value)))
            (put! (uc-string->string value)))
          (cdr lst))))

    (define (parse-blade basis-vector-names)
      (lambda (str)
        (let* ((basis-vector-names
                (->uc-string-list basis-vector-names))
               (str^ (uc-string-append (->uc-string str)
                                       (uc-string #\null)))
               (lst (list #f))
               (put! (put!-procedure lst))
               (vec-names (cons (string->uc-string "scalar")
                                basis-vector-names)))
          (let loop ()
            (cond
              ((snobol-match
                (p:seq
                 (p:maybe-many (p:span-char-set char-set:whitespace))
                 (p:seq
                  (p:assign-local
                   (apply p:alt (map p:lit vec-names))
                   'vec-name)
                  (p:maybe-many
                   (p:span-char-set char-set:whitespace))
                  (p:any wedge-characters)
                  (p:maybe-many
                   (p:span-char-set char-set:whitespace))))
                str^) =>
                (lambda (match-result)
                  (put! (uc-string->symbol
                         (getvar 'vec-name match-result)))
                  (uc-string-resize! str^ (car match-result))
                  (loop)))))
          (let ((match-result
                 (snobol-match
                  (p:seq
                   (p:assign-local
                    (apply p:alt (map p:lit vec-names))
                    'vec-name)
                   (p:maybe-many
                    (p:span-char-set char-set:whitespace))
                   (p:lit (uc-string #\null)))
                  str^)))
            (put! (uc-string->symbol
                   (getvar 'vec-name match-result))))
          (if (equal? (cdr lst) '(scalar))
            'scalar
            (cdr lst)))))

    (define (parse-blades-without-values basis-vector-names)
      (lambda (str)
        (let* ((basis-vector-names
                (->uc-string-list basis-vector-names))
               (str^ (uc-string-append (->uc-string str)
                                       (uc-string #\null)))
               (lst (list #f))
               (put! (put!-procedure lst)))
          (let loop ()
            (cond
              ((snobol-match
                (p:seq
                 (p:maybe-many (p:span-char-set char-set:whitespace))
                 (p:assign-local
                  (p:alt
                   (p:lit (uc-string #\null))
                   (p:lit (string->uc-string "scalar"))
                   (p:seq
                    (p:maybe-many
                     (p:seq                      
                      (apply p:alt (map p:lit basis-vector-names))
                      (p:maybe-many
                       (p:span-char-set char-set:whitespace))
                      (p:any wedge-characters)
                      (p:maybe-many
                       (p:span-char-set char-set:whitespace))))
                    (apply p:alt (map p:lit basis-vector-names))))
                  'basis-blade))
                str^) =>
                (lambda (match-result)
                  (let ((blade (getvar 'basis-blade match-result)))
                    (unless (uc-string=? blade (uc-string #\null))
                      (put! ((parse-blade basis-vector-names) blade))
                      (uc-string-resize! str^ (car match-result))
                      (loop)))))
              (else
               (error "unparseable mv basis blade spec"
                      (uc-string->string (->uc-string str))))))
          (cdr lst))))

    (define (parse-blades-with-values basis-vector-names)
      (lambda (str)
        (let* ((basis-vector-names
                (->uc-string-list basis-vector-names))
               (str^ (uc-string-append (->uc-string str)
                                       (uc-string #\null)))
               (lst (list #f))
               (put! (put!-procedure lst)))
          (let loop ()
            (cond
              ((snobol-match
                (p:seq
                 (p:maybe-many (p:span-char-set char-set:whitespace))
                 (p:assign-local
                  (p:alt
                   (p:lit (uc-string #\null))
                   (p:lit (string->uc-string "scalar"))
                   (p:seq
                    (p:maybe-many
                     (p:seq                      
                      (apply p:alt (map p:lit basis-vector-names))
                      (p:maybe-many
                       (p:span-char-set char-set:whitespace))
                      (p:any wedge-characters)
                      (p:maybe-many
                       (p:span-char-set char-set:whitespace))))
                    (apply p:alt (map p:lit basis-vector-names))))
                  'basis-blade)
                 (p:maybe
                  (p:seq
                   (p:maybe-many
                    (p:span-char-set char-set:whitespace))
                   (p:lit (uc-string #\=))
                   (p:maybe-many
                    (p:span-char-set char-set:whitespace))
                   (p:assign-local
                    (p:many (p:span-char-set char-set:graphic))
                    'value))))
                str^) =>
                (lambda (match-result)
                  (let ((blade (getvar 'basis-blade match-result))
                        (value (getvar 'value match-result)))
                    (unless (uc-string=? blade (uc-string #\null))
                      (put!
                       (if value
                         `(,((parse-blade basis-vector-names) blade)
                           ,(uc-string->string value))
                         ((parse-blade basis-vector-names) blade)))
                      (uc-string-resize! str^ (car match-result))
                      (loop)))))
              (else
               (error "unparseable smv basis blade spec"
                      (uc-string->string (->uc-string str))))))
          (cdr lst))))

    ))

