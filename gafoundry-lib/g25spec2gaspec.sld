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

(define-library (gafoundry-lib g25spec2gaspec)

  (import (scheme base)
          (scheme cxr)
          (scheme char)
          (scheme write)
          (scheme process-context)
          (only (srfi 1)
                drop-right take-right
                proper-list? append!
                any every filter)
          (srfi 14)
          (srfi 37)
          (only (srfi 152)
                string-drop string-every
                string-null? string-prefix?
                string-split string-trim-both)
          (gafoundry-lib define-record-factory)
          (gafoundry-lib match)
          (gafoundry-lib format)
          (gafoundry-lib version)
          (gafoundry-lib xml-parse)
          (gafoundry-lib uc-string)
          (gafoundry-lib snobol-match)
          (gafoundry-lib snobol-char-set))

  (export g25spec2gaspec)

  (begin

;;;---------------------------------------------------------------------

    (define (concatenate-string-elements elements)
      (apply string-append (filter string? elements)))

    (define (put-comments!-procedure put!)
      (lambda (elements)
        (for-each
         (match-lambda
           (`(comment ,(? string? str))
            (put! `(comment ,str)))
           (otherwise (if #f #f)))
         elements)))

    (define (put!-procedure lst)
      (let ((p lst))
        (lambda (entry)
          (set-cdr! p (list entry))
          (set! p (cdr p)))))

    (define (getvar key match-result)
      (and match-result
           (let ((p (assoc key (cdr match-result))))
             (and p (cdr p)))))

    (define (->uc-string obj)
      (cond ((uc-string? obj) obj)
            ((string? obj) (string->uc-string obj))
            ((symbol? obj) (symbol->uc-string obj))
            ((number? obj) (number->uc-string obj))
            (else
             (error "->uc-string: object type not implemented" obj))))

    (define (attr-number attr)
      (lambda (s)
        (and (symbol? s)
             (let ((match-result
                    (snobol-match
                     (p:seq
                      (p:lit attr)
                      (p:assign-local
                       (p:seq
                        (p:any "123456789")
                        (p:maybe-many (p:any "0123456789")))
                       'number))
                     (symbol->uc-string s))))
               (cond
                 ((getvar 'number match-result) => uc-string->number)
                 (else #f))))))

    (define (attr-string attr)
      (lambda (s)
        (and (symbol? s)
             (let ((match-result
                    (snobol-match
                     (p:seq
                      (p:lit attr)
                      (p:assign-local
                       (p:rem)
                       'option))
                     (symbol->uc-string s))))
               (cond
                 ((getvar 'option match-result) => uc-string->string)
                 (else #f))))))

;;;---------------------------------------------------------------------

    (define (sxml->gaspec sxml)

      (define dimension #f)
      (define basis-vector-names #f)

      (define (parse-metric-spec str)
        (let* ((str^ (uc-string-append (->uc-string str)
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
                 (p:lit (uc-string #\.))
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
          (cdr lst)))

      (define (parse-mv-basis-blades str)
        (let* ((str^ (uc-string-append (->uc-string str)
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
                      (p:lit (uc-string #\^))
                      (p:maybe-many
                       (p:span-char-set char-set:whitespace))))
                    (apply p:alt (map p:lit basis-vector-names))))
                  'basis-blade))
                str^) =>
                (lambda (match-result)
                  (let ((blade (getvar 'basis-blade match-result)))
                    (unless (uc-string=? blade (uc-string #\null))
                      (put! (parse-one-basis-blade blade))
                      (uc-string-resize! str^ (car match-result))
                      (loop)))))
              (else
               (error "unparseable mv basis blade spec"
                      (uc-string->string (->uc-string str))))))
          (cdr lst)))

      (define (parse-smv-basis-blades str)
        (let* ((str^ (uc-string-append (->uc-string str)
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
                      (p:lit (uc-string #\^))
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
                      (if value
                        (put! `(,(parse-one-basis-blade blade)
                                ,(uc-string->string value)))
                        (put! (parse-one-basis-blade blade)))
                      (uc-string-resize! str^ (car match-result))
                      (loop)))))
              (else
               (error "unparseable smv basis blade spec"
                      (uc-string->string (->uc-string str))))))
          (cdr lst)))

      (define (parse-one-basis-blade str)
        (let* ((str^ (uc-string-append str (uc-string #\null)))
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
                  (p:lit (uc-string #\^))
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
            (cdr lst))))

      (define (check-string . strlst)
        (lambda (str)
          (unless (any (lambda (s) (string=? s str)) strlst)
            (error "expected a string to be one of those listed"
                   str strlst))
          str))

      (define (check-symbol . strlst)
        (lambda (str)
          (string->symbol ((apply check-string strlst) str))))

      (define (g25bool->boolean str)
        (unless (and (string? str)
                     (or (string=? str "false")
                         (string=? str "true")))
          (error "expected \"false\" or \"true\"" str))
        (string=? str "true"))

      (define sxml->gaspec--entry-point
        (match-lambda
          (`(*TOP* . ,sxml)
           (sxml->gaspec sxml))
          (`((*PROCESSING-INSTRUCTIONS* . ,_) . ,sxml)
           (sxml->gaspec sxml))
          (`((g25spec . ,sxml))
           `(gaspec ,(g25spec->gaspec sxml)))
          (sxml
           (error "this might not be a g25spec"
                  (format #f "~Y" sxml)))))

      (define g25spec->gaspec
        (match-lambda
          (`((@ . ,g25spec-attributes) . ,g25spec-elements)
           (set-dimension! g25spec-attributes)
           (set-basis-vector-names! g25spec-elements)
           `(,@(map g25spec-attribute->gaspec g25spec-attributes)
             . ,(map g25spec-element->gaspec g25spec-elements)))))

      (define (set-dimension! g25spec-attributes)
        (let ((dimension-entry (assq 'dimension g25spec-attributes)))
          (unless (and dimension-entry
                       (= 2 (length dimension-entry))
                       (string? (cadr dimension-entry)))
            (error "no valid dimension entry found"))
          (set! dimension (str->dimension (cadr dimension-entry)))))

      (define (set-basis-vector-names! g25spec-elements)
        (let ((basisVectorNames-attributes
               (assq 'basisVectorNames g25spec-elements)))
          (unless (and basisVectorNames-attributes
                       (eq? '@ (caadr basisVectorNames-attributes))))
          (set! basis-vector-names
            (map symbol->uc-string
                 (basisVectorNames->gaspec
                  (cdadr basisVectorNames-attributes))))))

      (define g25spec-element->gaspec
        (match-lambda
          (`(inline (@ . ,inline-attributes))
           `(inline ,@(map inline-attribute->gaspec inline-attributes)))
          (`(floatType (@ . ,floatType-attributes))
           `(float-type ,@(map floatType-attribute->gaspec
                               floatType-attributes)))
          (`(basisVectorNames (@ . ,basisVectorNames-attributes))
           `(basis-vector-names ,(basisVectorNames->gaspec
                                  basisVectorNames-attributes)))
          (`(metric (@ . ,metric-attributes) . ,metric-elements)
           `(metric . ,(metric->gaspec metric-attributes
                                       metric-elements)))
          (`(unaryOperator (@ . ,unaryOperator-attributes))
           `(unary-operator ,@(map unaryOperator-attribute->gaspec
                                   unaryOperator-attributes)))
          (`(binaryOperator (@ . ,binaryOperator-attributes))
           `(binary-operator ,@(map binaryOperator-attribute->gaspec
                                    binaryOperator-attributes)))
          (`(mv (@ . ,mv-attributes) . ,mv-elements)
           `(mv . ,(mv->gaspec mv-attributes mv-elements)))
          (`(smv (@ . ,smv-attributes) . ,smv-elements)
           `(smv . ,(smv->gaspec smv-attributes smv-elements)))
          (`(constant (@ . ,constant-attributes) . ,constant-elements)
           `(constant . ,(constant->gaspec constant-attributes
                                           constant-elements)))
          (`(om (@ . ,om-attributes) . ,om-elements)
           `(om . ,(om->gaspec om-attributes om-elements)))
          (`(som (@ . ,som-attributes) . ,som-elements)
           `(som . ,(som->gaspec som-attributes som-elements)))
          (`(function (@ . ,function-attributes) . ,function-elements)
           `(function ,@(map function-attribute->gaspec
                             function-attributes)))
          (`(verbatim (@ . ,verbatim-attributes) . ,verbatim-elements)
           `(verbatim . ,(verbatim->gaspec verbatim-attributes
                                           verbatim-elements)))))

      (define (str->dimension str)
        (let ((n (string->number str)))
          (unless (and (exact-integer? n)
                       (positive? n))
            (error "dimension must be an exact positive integer" n))
          n))

      (define g25spec-attribute->gaspec
        (match-lambda
          (`(license ,(? string? str))
           `(license ,((check-symbol "custom" "gpl" "bsd") str)))
          (`(language ,(? string? str))
           `(language ,(string->symbol (string-downcase str))))
          (`(namespace ,(? string? str))
           `(namespace ,str))
          (`(coordStorage ,(? string? str))
           `(coord-storage ,((check-symbol "array" "variables") str)))
          (`(defaultOperatorBindings ,(? string? str))
           `(default-operator-bindings ,(g25bool->boolean str)))
          (`(dimension ,(? string? str))
           `(dimension ,(str->dimension str)))
          (`(testSuite ,(? string? str))
           `(test-suite ,(g25bool->boolean str)))
          (`(reportUsage ,(? string? str))
           `(report-usage ,(g25bool->boolean str)))
          (`(gmvCode ,(? string? str))
           `(gmv-code ,((check-symbol "expand" "runtime") str)))
          (`(parser ,(? string? str))
           `(parser ,((check-symbol "none" "builtin" "antlr") str)))
          (`(copyright ,(? string? str))
           `(copyright ,str))))

      (define inline-attribute->gaspec
        (match-lambda
          (`(constructors ,(? string? str))
           `(constructors ,(g25bool->boolean str)))
          (`(set ,(? string? str))
           `(set ,(g25bool->boolean str)))
          (`(assign ,(? string? str))
           `(assign ,(g25bool->boolean str)))
          (`(operators ,(? string? str))
           `(operators ,(g25bool->boolean str)))
          (`(functions ,(? string? str))
           `(functions ,(g25bool->boolean str)))))

      (define floatType-attribute->gaspec
        (match-lambda
          (`(type ,(? string? str))
           `(type ,str))
          (`(suffix ,(? string? str))
           `(suffix ,str))
          (`(prefix ,(? string? str))
           `(prefix ,str))))

      (define (basisVectorNames->gaspec attributes)
        (let ((lst (list #f)))
          (do ((i 1 (+ i 1))
               (p lst (cdr p)))
              ((= i (+ dimension 1)))
            (let* ((key (string->symbol
                         (string-append "name" (number->string i))))
                   (value (cadr (assq key attributes))))
              (set-cdr! p (list (string->symbol value)))))
          (cdr lst)))

      (define (metric->gaspec metric-attributes metric-elements)
        (let* ((lst (list #f))
               (put! (put!-procedure lst)))
          (define put-attribute!
            (match-lambda
              (`(name ,(? string? str))
               (put! `(name ,(string-downcase str))))
              (`(round ,(? string? str))
               (put! `(round ,(g25bool->boolean str))))))
          (define (put-element! elem)
            ;;
            ;; “sp” for the scalar product.
            ;;
            (put! `(sp . ,(parse-metric-spec elem))))
          (for-each put-attribute! metric-attributes)
          (for-each put-element! metric-elements)
          (cdr lst)))

      (define unaryOperator-attribute->gaspec
        (match-lambda
          (`(symbol ,(? string? str))
           `(symbol ,str))
          (`(prefix ,(? string? str))
           `(fixity ,(if (g25bool->boolean str) 'prefix 'suffix)))
          (`(function ,(? string? str))
           `(function ,str))))

      (define binaryOperator-attribute->gaspec
        (match-lambda
          (`(symbol ,(? string? str))
           `(symbol ,str))
          (`(function ,(? string? str))
           `(function ,str))))

      (define (mv->gaspec mv-attributes mv-elements)
        (let* ((lst (list #f))
               (put! (put!-procedure lst))
               (compress 'by-grade)
               (coord-order 'default)
               (mem-alloc 'full))
          (define put-attribute!
            (match-lambda
              (`(name ,(? string? str))
               (put! `(name ,str)))
              (`(compress ,(? string? str))
               (set! compress ((check-symbol "byGrade" "byGroup") str))
               (case compress
                 ((byGrade) (set! compress 'by-grade))
                 ((byGroup) (set! compress 'by-group)))
               (put! `(compress ,compress)))
              (`(coordinateOrder ,(? string? str))
               (set! coord-order ((check-symbol "default" "custom")
                                  str))
               (put! `(coordinate-order ,coord-order)))
              (`(memAlloc ,(? string? str))
               (set! mem-alloc ((check-symbol "full" "parityPure"
                                              "dynamic")
                                str))
               (when (eq? mem-alloc 'parityPure)
                 (set! mem-alloc 'parity-pure))
               (put! `(mem-alloc ,mem-alloc)))))
          (define (put-mv-elements!)
            (case compress
              ((by-grade) (put-mv-elements-by-grade!))
              ((by-group) (put-mv-elements-by-group!))
              (else (error "internal error: unexpected branch"))))
          (define (put-mv-elements-by-grade!)
            (put! `(blades . ,(parse-mv-basis-blades
                               (concatenate-string-elements
                                mv-elements)))))
          (define (put-mv-elements-by-group!)
            (put! `(blades . ,(map group->gaspec mv-elements))))
          (define group->gaspec
            (match-lambda
              (`(group . ,elements)
               `(group . ,(parse-mv-basis-blades
                           (concatenate-string-elements elements))))))
          (for-each put-attribute! mv-attributes)
          (when (eq? coord-order 'custom)
            (put-mv-elements!))
          (cdr lst)))

      (define (smv->gaspec smv-attributes smv-elements)
        (let* ((lst (list #f))
               (put! (put!-procedure lst)))
          (define put-attribute!
            (match-lambda
              (`(name ,(? string? str))
               (put! `(name ,str)))
              (`(const ,(? string? str))
               (put! `(const ,(g25bool->boolean str))))
              (`(type ,(? string? str))
               (put! `(type ,str)))))
          (for-each put-attribute! smv-attributes)
          (put! `(blades . ,(parse-smv-basis-blades
                             (concatenate-string-elements
                              smv-elements))))
          (cdr lst)))

      (define (constant->gaspec constant-attributes constant-elements)
        (let* ((lst (list #f))
               (put! (put!-procedure lst))
               (put-comments! (put-comments!-procedure put!)))
          (define put-attribute!
            (match-lambda
              (`(name ,(? string? str))
               (put! `(name ,str)))
              (`(type ,(? string? str))
               (put! `(type ,str)))))
          (for-each put-attribute! constant-attributes)
          (put! `(blades . ,(parse-smv-basis-blades
                             (concatenate-string-elements
                              constant-elements))))
          (put-comments! constant-elements)
          (cdr lst)))

      (define (om->gaspec om-attributes om-elements)
        (let* ((lst (list #f))
               (put! (put!-procedure lst))
               (name "<unknown>")
               (coord-order 'default))
          (define put-attribute!
            (match-lambda
              (`(name ,(? string? str))
               (set! name str)
               (put! `(name ,str)))
              (`(coordinateOrder ,(? string? str))
               (set! coord-order ((check-symbol "default" "custom")
                                  str))
               (put! `(coordinate-order ,coord-order)))))
          (for-each put-attribute! om-attributes)
          (when (eq? coord-order 'custom)
            (let ((domain (assq 'domain om-elements))
                  (range (assq 'range om-elements)))
              (unless domain
                (error "domain is missing for om" name))
              (put-outermorphism-basis-blades! put! domain range))
            (cdr lst))))

      (define (som->gaspec som-attributes som-elements)
        (let* ((lst (list #f))
               (put! (put!-procedure lst))
               (name "<unknown>"))
          (define put-attribute!
            (match-lambda
              (`(name ,(? string? str))
               (set! name str)
               (put! `(name ,str)))))
          (for-each put-attribute! som-attributes)
          (let ((domain (assq 'domain som-elements))
                (range (assq 'range som-elements)))
            (unless domain
              (error "domain is missing for som" name))
            (put-outermorphism-basis-blades! put! domain range))
          (cdr lst)))

      (define (put-outermorphism-basis-blades! put! domain range)
        (put! `(domain . ,(parse-mv-basis-blades
                           (concatenate-string-elements
                            (cdr domain)))))
        (when range
          (put! `(range . ,(parse-mv-basis-blades
                            (concatenate-string-elements
                             (cdr range)))))))

      (define function-attribute->gaspec
        (match-lambda
          (`(name ,(? string? str))
           `(name ,str))
          (`(outputName ,(? string? str))
           `(output-name ,str))
          (`(returnType ,(? string? str))
           `(return-type ,str))
          (`(,(? (attr-number "arg") attr) ,(? string? str))
           `(arg-type ,((attr-number "arg") attr) ,str))
          (`(,(? (attr-number "argName") attr) ,(? string? str))
           `(arg-name ,((attr-number "argName") attr) ,str))
          (`(,(? (attr-string "option") attr) ,(? string? str))
           `(option ,((attr-string "option") attr) ,str))
          (`(,(? (attr-string "floatType") attr) ,(? string? str))
           ;;
           ;; FIXME: Multiple floatType attributes in a single tag
           ;;        will trigger a parsing failure of the XML.
           ;;        Thus the current implementation cannot handle
           ;;        a g25spec that has multiple floatType in a
           ;;        single tag.
           ;;
           ;;        Emacs nxml mode will regard such XML as invalid.
           ;;
           ;;        One possible remedy is to replace every floatType
           ;;        attribute in the text with a floatTypeXXXX
           ;;        attribute, where the XXXX is unique for each
           ;;        instance in a tag. This implementation lets you
           ;;        preprocess your g25spec to have such unique
           ;;        floatType entries.
           ;;
           ;;        This workaround seems to already exist in Gaigen
           ;;        2.5 for filename in “verbatim”.
           ;;
           `(float-type ,str))
          (`(metric ,(? string? str))
           `(metric ,(string-downcase str)))
          (`(comment ,(? string? str))
           `(comment ,str))))

      (define (verbatim->gaspec verbatim-attributes verbatim-elements)
        (let* ((lst (list #f))
               (put! (put!-procedure lst))
               (position #f)
               (marker #f)
               (code-filename #f))
          (define put-attribute!
            (match-lambda
              (`(,(? (attr-string "filename") attr) ,(? string? str))
               ;;
               ;; All filenameX attributes get converted to (filename
               ;; ...) forms. It is assumed the reason for filenameX
               ;; is that XML does not let the same attribute appear
               ;; more than once.
               ;;
               (put! `(filename ,str)))
              (`(position ,(? string? str))
               (set! position ((check-symbol "top" "bottom"
                                             "before" "after")
                               str))
               (put! `(position ,position)))
              (`(marker ,(? string? str))
               (set! marker str)
               (put! `(marker ,marker)))
              (`(codeFilename ,(? string? str))
               (set! code-filename str)
               (put! `(code-filename ,code-filename)))))
          (for-each put-attribute! verbatim-attributes)
          (cond
            ((not position)
             (error "verbatim: position not set" verbatim-attributes))
            ((and (or (eq? position 'before) (eq? position 'after))
                  (not marker))
             (error "verbatim: marker not set" verbatim-attributes)))
          (unless code-filename
            (put! `(code ,(concatenate-string-elements
                           verbatim-elements))))
          (cdr lst)))

      (sxml->gaspec--entry-point sxml)

      ) ;; sxml->gaspec

;;;---------------------------------------------------------------------

    (define-record-factory <seed>

      (predicate> seed?)

      (constructor> initial-seed
                    (lambda (construct)
                      (lambda ()
                        (construct (list) ; positionals
                                   ))))

      ;;
      ;; Positional arguments.
      ;;
      (getter> 1 get-positionals)
      (setter> 1 set-positionals!
               (lambda (setter!)
                 (lambda (obj value)
                   (unless (and (proper-list? value)
                                (every string? value))
                     (error "expected proper list of strings" value))
                   (setter! obj value))))
      )

    (define (usage-handler exit-status)
      (format #t "FIXME~&") ;;;;;; FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
      (exit exit-status))

    (define options
      (list
       (option
        '("help") #f #f
        (lambda (opt name arg seed)
          (usage-handler 0)))
       (option
        '("version") #f #f
        (lambda (opt name arg seed)
          (show-version-and-exit 0)))
       ))

    (define (parse-arguments arguments)
      (define (handle-unknown-option opt name arg seed)
        (let ((port (current-error-port))
              (progname (car (command-line))))
          (format port "~a: unrecognized option: ~a~&"
                  progname name)
          (format port "Try “~a” --help' for more information.~&"
                  progname)
          (exit 1)))
      (define (handle-positionals str seed)
        (set-positionals!
         seed (append! (get-positionals seed) (list str)))
        seed)
      (args-fold arguments options
                 handle-unknown-option
                 handle-positionals
                 (initial-seed)))

    (define (exception-handler err)
      (let ((port (current-error-port)))
        (display "Error: " port)
        (cond ((error-object? err)
               (display (error-object-message err) port)
               (let ((irritants (error-object-irritants err)))
                 (unless (null? irritants)
                   (display ": " port)
                   (write irritants port))))
              ((string? err)
               (display err port))
              (else
               (write err port)))
        (newline port)
        (exit 1)))

    (define (g25spec2gaspec . arguments)
      (guard (exc (else (exception-handler exc)))
        (let* ((seed (parse-arguments arguments))
               (positionals (get-positionals seed)))
          (format #t "~Y"
                  (sxml->gaspec
                   (ssax:xml->sxml (current-input-port) (list)))))))

;;;---------------------------------------------------------------------

    ))
