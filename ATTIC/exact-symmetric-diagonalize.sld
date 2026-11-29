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

(define-library (exact-symmetric-diagonalize)

  (export exact-symmetric-diagonalize)

  (import (scheme base)
          (srfi 1))

  (begin

    (define (isqrt n)
      (let-values (((s r) (exact-integer-sqrt n)))
        s))

    ;; =========================================================================
    ;; 1. Polynomial Arithmetic over Q[x] (ascending: c0 + c1*x + ...)
    ;; =========================================================================

    (define (poly-trim p)
      (let loop ((r (reverse p)))
        (if (and (pair? r) (zero? (car r)))
          (loop (cdr r))
          (reverse r))))

    (define (poly-deg p)
      (- (length (poly-trim p)) 1))

    (define (poly-add a b)
      (poly-trim
       (let loop ((a a) (b b))
         (cond ((null? a) b)
               ((null? b) a)
               (else (cons (+ (car a) (car b))
                           (loop (cdr a) (cdr b))))))))

    (define (poly-sub a b)
      (poly-add a (map - b)))

    (define (poly-scale p s)
      (if (zero? s) '() (poly-trim (map (lambda (c) (* c s)) p))))

    (define (poly-mul a b)
      (if (or (null? a) (null? b)) '()
          (poly-trim
           (let loop ((a a) (shift 0))
             (if (null? a) '()
                 (poly-add (append (make-list shift 0)
                                   (map (lambda (x) (* (car a) x)) b))
                           (loop (cdr a) (+ shift 1))))))))

    (define (poly-divmod a b)
      (let* ((a (poly-trim a)) (b (poly-trim b))
             (da (poly-deg a)) (db (poly-deg b))
             (lb (last b)))
        (if (< da db)
          (values '() a)
          (let loop ((rem a) (quot (make-list (+ (- da db) 1) 0)))
            (let ((dr (poly-deg rem)))
              (if (< dr db)
                (values (poly-trim quot) rem)
                (let* ((shift (- dr db))
                       (coeff (/ (last rem) lb))
                       (term (append (make-list shift 0) (list coeff)))
                       (sub (poly-mul term b)))
                  (loop (poly-sub rem sub)
                        (poly-add quot term)))))))))

    (define (poly-deriv p)
      (if (or (null? p) (null? (cdr p)))
        '()
        (let loop ((coeffs (cdr p)) (deg 1))
          (if (null? coeffs)
            '()
            (cons (* (car coeffs) deg)
                  (loop (cdr coeffs) (+ deg 1)))))))

    (define (poly-monic p)
      (let ((p (poly-trim p)))
        (if (null? p)
          '()
          (let ((lc (last p)))
            (map (lambda (c) (/ c lc)) p)))))

    (define (poly-gcd a b)
      (let loop ((r0 (poly-monic a)) (r1 (poly-monic b)))
        (if (null? r1)
          r0
          (let-values (((q r2) (poly-divmod r0 r1)))
            (loop r1 (poly-monic r2))))))

    (define (poly-primitive-int p)
      ;; Converts Q[x] polynomial to primitive Z[x] with positive leading coeff
      (let* ((p (poly-trim p))
             (lcm-den (fold lcm 1 (map denominator p)))
             (int-p (map (lambda (c) (* c lcm-den)) p))
             (g (fold gcd 0 (map abs int-p)))
             (prim (map (lambda (c) (quotient c g)) int-p)))
        (if (< (last prim) 0)
          (map - prim)
          prim)))

    ;; =========================================================================
    ;; 2. Yun's Square-Free Factorization over Q[x]
    ;; =========================================================================

    (define (yun-square-free p)
      (let ((f (poly-monic p)))
        (if (<= (poly-deg f) 0)
          '()
          (let* ((df (poly-deriv f))
                 (c (poly-gcd f df)))
            (let-values (((w _) (poly-divmod f c))
                         ((y _) (poly-divmod df c)))
              (let loop ((w w) (y y) (i 1) (res '()))
                (let ((z (poly-sub y (poly-deriv w))))
                  (if (null? z)
                    (reverse (if (> (poly-deg w) 0)
                               (cons (cons (poly-monic w) i) res)
                               res))
                    (let ((a (poly-gcd w z)))
                      (let-values (((next-w _) (poly-divmod w a))
                                   ((next-y _) (poly-divmod z a)))
                        (loop next-w
                              next-y
                              (+ i 1)
                              (if (> (poly-deg a) 0)
                                (cons (cons (poly-monic a) i) res)
                                res))))))))))))

    ;; =========================================================================
    ;; 3. Modular Arithmetic & Cantor-Zassenhaus over F_p[x]
    ;; =========================================================================

    (define (mod-inv a m)
      (let loop ((r0 m) (r1 (modulo a m)) (t0 0) (t1 1))
        (if (zero? r1)
          (modulo t0 m)
          (let ((q (quotient r0 r1)))
            (loop r1 (- r0 (* q r1)) t1 (- t0 (* q t1)))))))

    (define (poly-mod p m)
      (poly-trim (map (lambda (c) (modulo c m)) p)))

    (define (poly-mod-sym p m)
      ;; Symmetric representatives in (-m/2, m/2]
      (let ((half (quotient m 2)))
        (poly-trim
         (map (lambda (c)
                (let ((r (modulo c m)))
                  (if (> r half) (- r m) r)))
              p))))

    (define (poly-mod-add a b m) (poly-mod (poly-add a b) m))
    (define (poly-mod-sub a b m) (poly-mod (poly-sub a b) m))
    (define (poly-mod-mul a b m) (poly-mod (poly-mul a b) m))

    (define (poly-mod-divmod a b m)
      (let* ((a (poly-mod a m)) (b (poly-mod b m))
             (da (poly-deg a)) (db (poly-deg b))
             (inv-lb (mod-inv (last b) m)))
        (if (< da db)
          (values '() a)
          (let loop ((rem a) (quot (make-list (+ (- da db) 1) 0)))
            (let ((dr (poly-deg rem)))
              (if (< dr db)
                (values (poly-mod quot m) rem)
                (let* ((shift (- dr db))
                       (coeff (modulo (* (last rem) inv-lb) m))
                       (term (append (make-list shift 0) (list coeff)))
                       (sub (poly-mod-mul term b m)))
                  (loop (poly-mod-sub rem sub m)
                        (poly-mod-add quot term m)))))))))

    (define (poly-mod-monic p m)
      (let ((p (poly-mod p m)))
        (if (null? p) '()
            (let ((inv-lc (mod-inv (last p) m)))
              (poly-mod (poly-scale p inv-lc) m)))))

    (define (poly-mod-gcd a b m)
      (let loop ((r0 (poly-mod-monic a m)) (r1 (poly-mod-monic b m)))
        (if (null? r1)
          r0
          (let-values (((q r2) (poly-mod-divmod r0 r1 m)))
            (loop r1 (poly-mod-monic r2 m))))))

    (define (poly-mod-pow base exp mod-p m)
      (let loop ((res '(1)) (b (let-values (((_ r) (poly-mod-divmod base mod-p m))) r)) (e exp))
        (cond ((zero? e) res)
              ((odd? e)
               (let-values (((_ next-res) (poly-mod-divmod (poly-mod-mul res b m) mod-p m))
                            ((_ next-b) (poly-mod-divmod (poly-mod-mul b b m) mod-p m)))
                 (loop next-res next-b (quotient e 2))))
              (else
               (let-values (((_ next-b) (poly-mod-divmod (poly-mod-mul b b m) mod-p m)))
                 (loop res next-b (quotient e 2)))))))

    (define (distinct-degree-factor f p)
      ;; f is monic square-free in F_p[x]
      (let loop ((i 1) (f-star f) (h '(0 1)) (res '()))
        (if (< (poly-deg f-star) (* 2 i))
          (if (> (poly-deg f-star) 0)
            (cons (cons f-star (poly-deg f-star)) res)
            res)
          (let* ((next-h (poly-mod-pow h p f-star p))
                 (g (poly-mod-gcd (poly-mod-sub next-h '(0 1) p) f-star p)))
            (if (> (poly-deg g) 0)
              (let-values (((next-f _) (poly-mod-divmod f-star g p)))
                (let-values (((_ rem-h) (poly-mod-divmod next-h next-f p)))
                  (loop (+ i 1) next-f rem-h (cons (cons g i) res))))
              (loop (+ i 1) f-star next-h res))))))

    (define (random-poly-mod deg p seed)
      ;; Deterministic pseudo-random polynomial of degree < deg over F_p
      (let loop ((k 0) (s seed) (acc '()))
        (if (= k deg)
          (values (poly-mod acc p) s)
          (let ((next-s (modulo (+ (* s 1103515245) 12345) 2147483647)))
            (loop (+ k 1) next-s (cons (modulo next-s p) acc))))))

    (define (equal-degree-split g d p seed)
      ;; Splits product g of r irreducible factors of degree d over F_p (odd p)
      (let ((n (poly-deg g)))
        (if (= n d)
          (list g)
          (let ((exp (quotient (- (expt p d) 1) 2)))
            (let try ((s seed))
              (let-values (((a next-s) (random-poly-mod n p s)))
                (if (<= (poly-deg a) 0)
                  (try (+ next-s 1))
                  (let ((g1 (poly-mod-gcd a g p)))
                    (if (and (> (poly-deg g1) 0) (< (poly-deg g1) n))
                      (let-values (((g2 _) (poly-mod-divmod g g1 p)))
                        (append (equal-degree-split g1 d p (+ next-s 1))
                                (equal-degree-split g2 d p (+ next-s 2))))
                      (let* ((b (poly-mod-sub (poly-mod-pow a exp g p) '(1) p))
                             (g2 (poly-mod-gcd b g p)))
                        (if (and (> (poly-deg g2) 0) (< (poly-deg g2) n))
                          (let-values (((g3 _) (poly-mod-divmod g g2 p)))
                            (append (equal-degree-split g2 d p (+ next-s 3))
                                    (equal-degree-split g3 d p (+ next-s 4))))
                          (try (+ next-s 5)))))))))))))

    (define (factor-mod-p f p)
      (let ((ddf (distinct-degree-factor (poly-mod-monic f p) p)))
        (append-map (lambda (pair)
                      (equal-degree-split (car pair) (cdr pair) p 42))
                    ddf)))

    ;; =========================================================================
    ;; 4. Linear Hensel Lifting & Factor Recombination over Z[x]
    ;; =========================================================================

    (define (poly-mod-xgcd a b p)
      ;; Returns (values g s t) with sa + tb = g (mod p), g monic
      (let loop ((r0 (poly-mod a p)) (r1 (poly-mod b p))
                 (s0 '(1)) (s1 '()) (t0 '()) (t1 '(1)))
        (if (null? r1)
          (let ((inv-lc (mod-inv (last r0) p)))
            (values (poly-mod (poly-scale r0 inv-lc) p)
                    (poly-mod (poly-scale s0 inv-lc) p)
                    (poly-mod (poly-scale t0 inv-lc) p)))
          (let-values (((q r2) (poly-mod-divmod r0 r1 p)))
            (loop r1 r2
                  s1 (poly-mod-sub s0 (poly-mod-mul q s1 p) p)
                  t1 (poly-mod-sub t0 (poly-mod-mul q t1 p) p))))))

    (define (poly-set-lc p lc)
      (append (drop-right p 1) (list lc)))

    (define (hensel-lift-pair f g h p bound)
      ;; f = g*h (mod p), g monic, lc(h) = lc(f)
      (let-values (((_ s t) (poly-mod-xgcd g h p)))
        (let loop ((G g) (H (poly-set-lc h (last f))) (mod-m p))
          (if (> mod-m bound)
            (values G H)
            (let* ((next-m (* mod-m p))
                   (e (poly-mod-sub f (poly-mul G H) next-m))
                   (e-div (poly-mod (map (lambda (c) (quotient c mod-m)) e) p)))
              (let-values (((q r) (poly-mod-divmod (poly-mod-mul s e-div p) H p)))
                (let* ((dG r)
                       (dH (poly-mod-add (poly-mod-mul t e-div p)
                                         (poly-mod-mul G q p) p))
                       (next-G (poly-mod-add G (poly-scale dG mod-m) next-m))
                       (next-H (poly-mod-add H (poly-scale dH mod-m) next-m)))
                  (loop next-G next-H next-m))))))))

    (define (hensel-lift-multi f factors p bound)
      (if (null? (cdr factors))
        (list (poly-mod-sym f (let loop ((m p)) (if (> m bound) m (loop (* m p))))))
        (let* ((g (car factors))
               (h-rest (fold (lambda (x acc) (poly-mod-mul x acc p)) '(1) (cdr factors)))
               (lc-f (last f))
               (h-scaled (poly-mod-mul (list lc-f) h-rest p)))
          (let-values (((G H) (hensel-lift-pair f g h-scaled p bound)))
            (cons G (hensel-lift-multi H (cdr factors) p bound))))))

    (define (landau-mignotte-bound f)
      (let* ((d (poly-deg f))
             (norm2 (isqrt (fold + 0 (map (lambda (c) (* c c)) f))))
             (half-d (quotient d 2))
             (binom (let loop ((k 1) (acc 1))
                      (if (> k half-d) acc
                          (loop (+ k 1) (quotient (* acc (- (+ d 1) k)) k))))))
        (* 2 (+ norm2 1) binom)))

    (define (find-good-prime f)
      (let loop ((p 3))
        (let ((fp (poly-mod f p)))
          (if (and (= (poly-deg fp) (poly-deg f))
                   (zero? (poly-deg (poly-mod-gcd fp (poly-deriv fp) p))))
            p
            (loop (next-odd-prime (+ p 2)))))))

    (define (next-odd-prime n)
      (let is-prime ((d 3))
        (cond ((> (* d d) n) n)
              ((zero? (remainder n d)) (next-odd-prime (+ n 2)))
              (else (is-prime (+ d 2))))))

    (define (combinations lst k)
      (cond ((zero? k) '(()))
            ((null? lst) '())
            (else (append (map (lambda (c) (cons (car lst) c))
                               (combinations (cdr lst) (- k 1)))
                          (combinations (cdr lst) k)))))

    (define (recombine-factors f mod-factors mod-m)
      ;; Recombines lifted modular factors into true Z[x] irreducible factors
      (let loop ((curr-f f) (rem-factors mod-factors) (s 1) (true-factors '()))
        (cond ((<= (poly-deg curr-f) 0) true-factors)
              ((> (* 2 s) (length rem-factors))
               (cons (poly-monic curr-f) true-factors))
              (else
               (let search ((subsets (combinations rem-factors s)))
                 (if (null? subsets)
                   (loop curr-f rem-factors (+ s 1) true-factors)
                   (let* ((sub (car subsets))
                          (lc (last curr-f))
                          (prod (fold (lambda (g acc) (poly-mod-mul g acc mod-m))
                                      (list lc) sub))
                          (cand (poly-primitive-int (poly-mod-sym prod mod-m))))
                     (if (and (> (poly-deg cand) 0)
                              (<= (poly-deg cand) (poly-deg curr-f)))
                       (let-values (((q r) (poly-divmod curr-f cand)))
                         (if (null? r)
                           (let ((next-rem (remove (lambda (x) (member x sub)) rem-factors)))
                             (loop (poly-primitive-int q) next-rem s
                                   (cons (poly-monic cand) true-factors)))
                           (search (cdr subsets))))
                       (search (cdr subsets))))))))))

    (define (factor-square-free-z f-q)
      (let ((f (poly-primitive-int f-q)))
        (if (<= (poly-deg f) 1)
          (list (poly-monic f))
          (let* ((p (find-good-prime f))
                 (mod-fs (factor-mod-p f p)))
            (if (= (length mod-fs) 1)
              (list (poly-monic f))
              (let* ((bound (landau-mignotte-bound f))
                     (mod-m (let loop ((m p)) (if (> m bound) m (loop (* m p)))))
                     (lifted (hensel-lift-multi f mod-fs p bound)))
                (recombine-factors f lifted mod-m)))))))

    (define (factor-poly-complete cp)
      ;; Returns list of distinct monic irreducible factors over Q[x]
      (let ((sqf-pairs (yun-square-free cp)))
        (append-map (lambda (pair) (factor-square-free-z (car pair)))
                    sqf-pairs)))

    ;; =========================================================================
    ;; 5. Characteristic Polynomial via Faddeev-LeVerrier
    ;; =========================================================================

    (define (mat-mul A B)
      (let ((n (length A)))
        (map (lambda (row)
               (map (lambda (j)
                      (fold + 0 (map (lambda (a k) (* a (list-ref (list-ref B k) j)))
                                     row (iota n))))
                    (iota n)))
             A)))

    (define (mat-trace A)
      (fold + 0 (map list-ref A (iota (length A)))))

    (define (mat-id n)
      (map (lambda (i)
             (map (lambda (j) (if (= i j) 1 0)) (iota n)))
           (iota n)))

    (define (mat-add-scaled A s)
      (let ((n (length A)))
        (map (lambda (row i)
               (map (lambda (val j) (if (= i j) (+ val s) val))
                    row (iota n)))
             A (iota n))))

    (define (char-poly A)
      (let* ((n (length A))
             (coeffs (make-vector (+ n 1) 0)))
        (vector-set! coeffs n 1)
        (let loop ((k 1) (M (mat-id n)))
          (if (> k n)
            (vector->list coeffs)
            (let* ((AM (mat-mul A M))
                   (c (- (/ (mat-trace AM) k))))
              (vector-set! coeffs (- n k) c)
              (loop (+ k 1) (mat-add-scaled AM c)))))))

    ;; =========================================================================
    ;; 6. Quotient Extension Field K = Q[x]/(mod-poly) & Exact Linear Algebra
    ;; =========================================================================

    (define (ext-add a b) (poly-add a b))

    (define (ext-sub a b) (poly-sub a b))

    (define (ext-mul a b mod-poly)
      (let-values (((q r) (poly-divmod (poly-mul a b) mod-poly)))
        r))

    (define (ext-inv a mod-poly)
      (let loop ((r0 mod-poly) (r1 (poly-trim a)) (t0 '()) (t1 '(1)))
        (if (null? r1)
          (let ((c (car r0)))
            (map (lambda (x) (/ x c)) t0))
          (let-values (((q r2) (poly-divmod r0 r1)))
            (loop r1 r2 t1 (poly-sub t0 (poly-mul q t1)))))))

    (define (ext-dot u v mod-poly)
      (fold (lambda (ui vi acc)
              (ext-add acc (ext-mul ui vi mod-poly)))
            '() u v))

    (define (gram-schmidt-ext basis mod-poly)
      (let loop ((vecs basis) (ortho '()))
        (if (null? vecs)
          (reverse ortho)
          (let* ((v (car vecs))
                 (proj-v
                  (fold (lambda (u acc)
                          (let* ((num (ext-dot v u mod-poly))
                                 (den (ext-dot u u mod-poly))
                                 (coeff (ext-mul num (ext-inv den mod-poly) mod-poly))
                                 (scaled-u (map (lambda (ui) (ext-mul coeff ui mod-poly)) u)))
                            (map ext-sub acc scaled-u)))
                        v ortho)))
            (loop (cdr vecs) (cons proj-v ortho))))))

    (define (lift-matrix A mod-poly)
      (let ((n (length A)))
        (map (lambda (row i)
               (map (lambda (val j)
                      (if (= i j)
                        (ext-sub '(0 1) (list val))
                        (list (- val))))
                    row (iota n)))
             A (iota n))))

    (define (rref-ext M mod-poly)
      (let* ((rows (length M))
             (cols (length (car M)))
             (mat (list->vector (map list->vector M))))
        (let loop ((r 0) (c 0) (pivots '()))
          (if (or (>= r rows) (>= c cols))
            (values (map vector->list (vector->list mat)) (reverse pivots))
            (let find-piv ((i r))
              (cond ((>= i rows) (loop r (+ c 1) pivots))
                    ((null? (vector-ref (vector-ref mat i) c))
                     (find-piv (+ i 1)))
                    (else
                     (let ((tmp (vector-ref mat r)))
                       (vector-set! mat r (vector-ref mat i))
                       (vector-set! mat i tmp))
                     (let* ((piv (vector-ref (vector-ref mat r) c))
                            (inv-piv (ext-inv piv mod-poly)))
                       (do ((j c (+ j 1))) ((>= j cols))
                         (vector-set! (vector-ref mat r) j
                                      (ext-mul (vector-ref (vector-ref mat r) j)
                                               inv-piv mod-poly)))
                       (do ((k 0 (+ k 1))) ((>= k rows))
                         (unless (= k r)
                           (let ((factor (vector-ref (vector-ref mat k) c)))
                             (unless (null? factor)
                               (do ((j c (+ j 1))) ((>= j cols))
                                 (vector-set! (vector-ref mat k) j
                                              (ext-sub (vector-ref (vector-ref mat k) j)
                                                       (ext-mul factor
                                                                (vector-ref (vector-ref mat r) j)
                                                                mod-poly))))))))
                       (loop (+ r 1) (+ c 1) (cons c pivots))))))))))

    (define (nullspace-ext M mod-poly)
      (let-values (((rref-mat pivots) (rref-ext M mod-poly)))
        (let* ((n (length (car M)))
               (free-cols (remove (lambda (c) (member c pivots)) (iota n))))
          (map (lambda (fc)
                 (map (lambda (j)
                        (cond ((= j fc) '(1))
                              ((member j pivots)
                               => (lambda (p-tail)
                                    (let ((row-idx (- (length pivots) (length p-tail))))
                                      (ext-sub '() (list-ref (list-ref rref-mat row-idx) fc)))))
                              (else '())))
                      (iota n)))
               free-cols))))

    ;; =========================================================================
    ;; 7. Main Entry Point
    ;; =========================================================================

    (define (exact-symmetric-diagonalize A)
      ;; Returns (values P-cols D-diag N-diag) satisfying A = P * D * N^-1 * P^T
      ;; Entries are coefficient lists in Q[x]/(f_i(x))
      (let* ((cp (char-poly A))
             (factors (factor-poly-complete cp)))
        (let loop ((fs factors) (P-cols '()) (D-diag '()) (N-diag '()))
          (if (null? fs)
            (values P-cols D-diag N-diag)
            (let* ((f (car fs))
                   (eig-mat (lift-matrix A f))
                   (raw-basis (nullspace-ext eig-mat f))
                   (ortho-basis (if (> (length raw-basis) 1)
                                  (gram-schmidt-ext raw-basis f)
                                  raw-basis))
                   (eig-val (if (= (poly-deg f) 1)
                              (list (- (/ (car f) (cadr f))))
                              '(0 1)))
                   (norms (map (lambda (v) (ext-dot v v f)) ortho-basis)))
              (loop (cdr fs)
                    (append P-cols ortho-basis)
                    (append D-diag (make-list (length ortho-basis) eig-val))
                    (append N-diag norms)))))))

    ))
