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

(define-library (gafoundry-lib combinators)

  (export thrush λ~> lambda~>
          thrush+ ~>
          thrush* ~>*
          thrush-and λand~> lambda-and~>
          thrush+-and and~>
          thrush*-and and~>*

          thrush-syntax λσ~>
          thrush+-syntax σ~>
          thrush*-syntax σ~>*

          join wind-pre wind-post wind
          join* wind-pre* wind-post* wind*

          cps uncps
          λcps~> lambda-cps~>
          cps~>*

          define-cps-syntax define-cpsσ
          define-uncps-syntax define-uncpsσ
          cps-syntax cpsσ
          uncps-syntax uncpsσ
          lambda-cps-syntax~> λcpsσ~>
          cps-syntax~>* cpsσ~>*

          expand-thrush*-syntax expandσ~>*
          expand-cps-syntax~>* expand-cpsσ~>*
          bind*

          lambda-if λif

          alternatives cps-alternatives)

  (import (scheme base)
          (only (srfi 1) car+cdr cons* null-list?))

  (begin
            
;;;---------------------------------------------------------------------

    (define (thrush-maker custom)
      ;;
      ;; Creates ‘point-free’ combinators known to Racket programmers.
      ;;
      ;; It is hoped this implementation is reëntrant.
      ;;
      (lambda (proc . proc*)
        (lambda val*
          (define (loop proc* val*)
            (if (null-list? proc*)
              (apply values val*)
              (let-values (((proc proc*) (car+cdr proc*)))
                (custom loop proc proc* val*))))
          (custom loop proc proc* val*))))

    (define thrush
      ;;
      ;; A ‘point-free’ combinator known to Racket programmers.
      ;;
      ;; (thrush f g h) returns a procedure whose data flow is
      ;; input-values => f => g => h => output-values
      ;;
      ;; One may wish to use this along with SRFI-26 (pipchix
      ;; general-purpose cut).
      ;;
      (thrush-maker
       (lambda (loop proc proc* val*)
         (let-values ((val* (apply proc val*)))
           (loop proc* val*)))))

    (define λ~>
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush)

    (define lambda~>
      ;;
      ;; A synonym without Greek script.
      ;;
      thrush)

    (define thrush+
      ;;
      ;; A combinator known to Racket programmers. It is also a
      ;; generalization of the CHICKEN Scheme ‘clojurian’ combinators.
      ;;
      ;; One may wish to use this along with SRFI-26 (cut and cute).
      ;;
      (lambda (val . proc*)
        (if (pair? proc*)
          ((apply thrush proc*) val)
          val)))

    (define ~>
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush+)

    (define thrush*
      ;;
      ;; Another Racket combinator. One can write
      ;;
      ;;   ((thrush* 1 2 3) proc1 proc2 proc3)
      ;;
      ;; instead of
      ;;
      ;;   ((thrush proc1 proc2 proc3) 1 2 3)
      ;;
      ;; or
      ;;
      (lambda val*
        (lambda proc*
          (call-with-values
              (lambda () (apply values val*))
            (apply thrush proc*)))))

    (define ~>*
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush*)

    (define thrush-and
      ;;
      ;; Short-circuiting thrush. Stops and returns #f as soon as any
      ;; procedure returns the single value #f.
      ;;
      (let ((short-circuit? (lambda (val*)
                              (and (pair? val*)
                                   (null? (cdr val*))
                                   (not (car val*))))))
        (thrush-maker
         (lambda (loop proc proc* val*)
           (and (not (short-circuit? val*))
                (let-values ((val* (apply proc val*)))
                  (loop proc* val*)))))))

    (define λand~>
      ;;
      ;; Racket’s synonym.
      ;;
      thrush-and)

    (define lambda-and~>
      ;;
      ;; A synonym without Greek script.
      ;;
      thrush-and)

    (define thrush+-and
      ;;
      ;; Short-circuiting thrush+
      ;;
      (lambda (val . proc*)
        (if (pair? proc*)
          ((apply thrush-and proc*) val)
          val)))

    (define and~>
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush+-and)

    (define thrush*-and
      ;;
      ;; Short-circuiting thrush*
      ;;
      (lambda val*
        (lambda proc*
          (call-with-values
              (lambda () (apply values val*))
            (apply thrush-and proc*)))))

    (define and~>*
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush*-and)

;;;-------------------------------------------------------------------

    (define-syntax thrush-syntax
      ;;
      ;; A syntactic equivalent of the ‘thrush’ combinator:
      ;;
      ;;   (let-syntax ((macro (thrush-syntax f1 f2 f3 ...)))
      ;;     (macro val1 val2 val3 ...))
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ . val*) (thrush-syntax-aux f* val*))))))

    (define-syntax λσ~>
      ;;
      ;; A synonym for thrush-syntax
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ . val*) (thrush-syntax-aux f* val*))))))

    (define-syntax thrush-syntax-aux
      (syntax-rules ()
        ((¶ (f) val*)
         (f . val*))
        ((¶ (f . f*) val*)
         (thrush-syntax-aux f* ((f . val*))))))

    (define-syntax thrush+-syntax
      ;;
      ;; A syntactic equivalent of the ‘thrush+’ combinator:
      ;;
      ;;   (thrush+-syntax val f1 f2 f3 ...)
      ;;
      (syntax-rules () ((¶ val . f*) (let-syntax ((macro (thrush-syntax . f*))) (macro val)))))

    (define-syntax σ~>
      ;;
      ;; A synonym for thrush+-syntax
      ;;
      (syntax-rules () ((¶ val . f*) (let-syntax ((macro (thrush-syntax . f*))) (macro val)))))

    (define-syntax thrush*-syntax
      ;;
      ;; A syntactic equivalent of the ‘thrush*’ combinator:
      ;;
      ;;   (let-syntax ((macro (thrush*-syntax val1 val2 val3 ...)))
      ;;     (macro f1 f2 f3 ...))
      ;;
      (syntax-rules () ((¶ . val*) (syntax-rules () ((µ f . f*) (thrush-syntax-aux (f . f*) val*))))))

    (define-syntax σ~>*
      ;;
      ;; A synonym for thrush*-syntax
      ;;
      (syntax-rules () ((¶ . val*) (syntax-rules () ((µ f . f*) (thrush-syntax-aux (f . f*) val*))))))

;;;-------------------------------------------------------------------

    (define (join proc . proc*)
      ;;
      ;; Join one-to-one procedures in parallel to make an n-to-n
      ;; procedure. This combinator may be familiar to Racket programmers.
      ;;
      (lambda (x . x*)
        (apply values
               (cons (proc x)
                     (let recurs ((proc* proc*)
                                  (x* x*))
                       (if (pair? proc*)
                         (cons ((car proc*) (car x*))
                               (recurs (cdr proc*) (cdr x*)))
                         '()))))))

    (define (wind-pre f g . g*)
      ;;
      ;; This combinator may be familiar to Racket programmers. Values
      ;; first go through a ‘join’ of the g and then are passed to f.
      ;;
      (let ((proc (apply join (cons g g*))))
        (wind-inner-outer proc f)))

    (define (wind-post f g . g*)
      ;;
      ;; This combinator may be familiar to Racket programmers. The output
      ;; values of f are passed through the ‘join’ of the g.
      ;;
      (let ((proc (apply join (cons g g*))))
        (wind-inner-outer f proc)))

    (define (wind f g . g*)
      ;;
      ;; This combinator may be familiar to Racket programmers. It
      ;; combines ‘wind-pre’ and ‘wind-post’. Values go through the ‘join’
      ;; of the g, then through f, then they go through the ‘join’ of the
      ;; h.
      ;;
      (let ((pre (apply wind-pre (cons* f g g*))))
        (lambda (h . h*)
          (apply wind-post (cons* pre h h*)))))

    (define (join* proc)
      ;;
      ;; Apply a procedure to multiple values. This combinator may be
      ;; familiar to Racket programmers.
      ;;
      (lambda (x . x*)
        (apply values
               (cons (proc x)
                     (let recurs ((x* x*))
                       (if (pair? x*)
                         (cons (proc (car x*))
                               (recurs (cdr x*)))
                         '()))))))

    (define (wind-pre* f g)
      ;;
      ;; wind-pre for join*
      ;;
      (let ((proc (join* g)))
        (wind-inner-outer proc f)))

    (define (wind-post* f g)
      ;;
      ;; wind-post for join*
      ;;
      (let ((proc (join* g)))
        (wind-inner-outer f proc)))

    (define (wind* f g h)
      ;;
      ;; wind for join*
      ;;
      (let ((pre (wind-pre* f g)))
        (wind-post* pre h)))

    (define (wind-inner-outer inner outer)
      (lambda (x . x*)
        (call-with-values
            (lambda () (apply inner (cons x x*)))
          outer)))

;;;-------------------------------------------------------------------

    (define (cps proc)
      ;;
      ;; Return a continuation-passing style variant of a procedure:
      ;;
      ;;     ((cps proc) k . arg*) --> (k (proc . arg*))
      ;;
      (lambda (k . arg*)
        (call-with-values (lambda () (apply proc arg*)) k)))

    (define uncps
      ;;
      ;; Return an ordinary variant of a continuation-passing style
      ;; procedure:
      ;;
      ;;     ((uncps proc) . arg*) --> (proc identity . arg*)
      ;;
      (let ((identity (lambda x* (apply values x*))))
        (lambda (proc)
          (lambda arg*
            (apply proc (cons identity arg*))))))

    (define (λcps~> proc . proc*)
      ;;
      ;; (λcps~> f g h ...) links a chain of continuation-passing style
      ;; procedures.
      ;;
      ;; λcps~> is proof that continuation-passing style and the thrush
      ;; combinator are equivalent to each other.
      ;;
      (let ((f* (map uncps (cons proc proc*))))
        (cps (apply thrush f*))))

    (define lambda-cps~>
      ;;
      ;; A synonym.
      ;;
      λcps~>)

    (define (cps~>* k . val*)
      ;;
      ;; A continuation-passing style equivalent of the thrush*
      ;; combinator:
      ;;
      ;;    ((cps~>* k val1 val2 ...) proc1 proc2 ...)
      ;;
      ;;      where proc1, proc2, etc., are cps procedures.
      ;;
      (let ((local~>* (apply thrush* val*)))
        (lambda proc*
          (let ((f* (map uncps proc*)))
            (call-with-values (lambda () (apply local~>* f*)) k)))))

;;;-------------------------------------------------------------------

    (define-syntax define-cps-syntax
      ;;
      ;; Define a continuation-passing style macro. Start from an ordinary
      ;; macro or procedure f:
      ;;
      ;;     (define-cps-syntax cps-macro f) ==>
      ;;
      ;;           (cps-macro k . arg*) --> (k (f . arg*))
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((¶ f) (syntax-rules () ((µ k . t*) (k (f . t*))))))))))

    (define-syntax define-cpsσ
      ;;
      ;; A synonym for define-cps-syntax
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((¶ f) (syntax-rules () ((µ k . t*) (k (f . t*))))))))))

    (define-syntax define-uncps-syntax
      ;;
      ;; Define an ordinary macro from a continuation-passing style macro
      ;; or procedure f.
      ;;
      ;;     (define-uncps-syntax uncps-macro f) ==>
      ;;
      ;;           (uncps-macro . arg*) --> (f identity . arg*))
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((¶ f) (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*))))))))))

    (define-syntax define-uncpsσ
      ;;
      ;; A synonym for define-uncps-syntax
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((¶ f) (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*))))))))))

    (define-syntax cps-syntax
      ;;
      ;; Create a macro that is in functional continuation-passing style.
      ;; Start from an ordinary macro or procedure f:
      ;;
      ;;     (let-syntax ((cps-macro (cps-syntax f)))
      ;;       (cps-macro k . arg*))      -->     (k (f . arg*))
      ;;
      ;; This is likely not to work if f is a macro, however, if the macro
      ;; is not already expanded and the call to cps-syntax is within the
      ;; macro definition.
      ;;
      (syntax-rules () ((¶ f) (syntax-rules () ((µ k . t*) (k (f . t*)))))))

    (define-syntax cpsσ ;; A synonym for cps-syntax
      (syntax-rules () ((¶ f) (syntax-rules () ((µ k . t*) (k (f . t*)))))))

    (define-syntax uncps-syntax
      ;;
      ;; Create an ordinary macro from a macro that is in functional
      ;; continuation-passing style.
      ;;
      ;;     (let-syntax ((uncps-syntax-fact (uncps-syntax cps-macro)))
      ;;       (uncps-macro . args*))
      ;;
      (syntax-rules () ((¶ f) (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*)))))))

    (define-syntax uncpsσ ;; A synonym for uncps-syntax
      (syntax-rules () ((¶ f) (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*)))))))

    (define-syntax lambda-cps-syntax~>
      ;;
      ;; A syntactic analog of λcps~>
      ;;
      ;; The f* may be both macros and procedures.
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ k . val*) (lambda-cps-syntax~>-aux f* k val*))))))

    (define-syntax λcpsσ~>
      ;;
      ;; A synonym for lambda-cps-syntax~>
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ k . val*) (lambda-cps-syntax~>-aux f* k val*))))))

    (define-syntax cps-syntax~>*
      ;;
      ;; A syntactic analog of cps~>*
      ;;
      (syntax-rules () ((¶ k . val*) (syntax-rules () ((µ f . f*) (lambda-cps-syntax~>-aux (f . f*) k val*))))))

    (define-syntax cpsσ~>*
      ;;
      ;; A synonym for cps-syntax~>*
      ;;
      (syntax-rules () ((¶ k . val*) (syntax-rules () ((µ f . f*) (lambda-cps-syntax~>-aux (f . f*) k val*))))))

    (define-syntax lambda-cps-syntax~>-aux
      ;;
      ;; This implementation ignores the usual presentation of
      ;; continuation-passing style. Instead we use equivalence of CPS
      ;; to the thrush combinator. The result, you may notice, is
      ;; essentially the same as the usual presentation that is full
      ;; of nested lambdas. One merely need merge the identity
      ;; procedures more fully with the procedures they wrap (or use
      ;; identity macros, if possible).
      ;;
      ;; This result was not by design. It is one of those things that
      ;; works out when we ignore the complicated stuff too often
      ;; presented to us, and instead seek for ourselves a much
      ;; simpler explanation. I was surprised and very pleased to see
      ;; such simplicity, though it should have been obvious if facts
      ;; had been presented properly. Both the thrush and
      ;; continuation-passing style are merely lining up procedures
      ;; and passing the output value of one as the input to the next.
      ;; The big nests of lambdas, you can see here, arise naturally
      ;; as consequence of treating an identity procedure (or macro)
      ;; as a kind of ‘standard continuation’ that couples procedures.
      ;;
      ;; A corollary is that ‘concatenative’ languages such as Forth
      ;; also are equivalent to continuation-passing style. Indeed,
      ;; the foregoing discussion shows that subroutine-threaded Forth
      ;; code requires no call stack. It is obvious that tail calls
      ;; can be optimized, and such tail-call optimization is easily
      ;; done. But also, where necessary, continuations can be passed
      ;; on an operand stack and used as ‘gotos’.
      ;;
      ;; Imagine, for instance, a ‘word’ comprising several calls to
      ;; other ‘words’ in sequence. The final call is optimized to a
      ;; jump. But what of the others? Normally they would be compiled
      ;; to ‘call’ instructions. But what if, instead, a return
      ;; address is pushed to an operand stack and a ‘jump’
      ;; instruction is compiled? Then the pushed return address is a
      ;; continuation, and the code is now in continuation-passing
      ;; style.
      ;;
      ;; But suppose we view the ordinary Forth call stack as being a
      ;; second operand stack, specially for continuations. Then the
      ;; Forth code was in continuation-passing style all along!
      ;; Except now we start to think of doing more interesting things
      ;; with the call stack than we might have thought of before.
      ;;
      ;; This is all that continuation-passing style is. There is no
      ;; great mystery or ugliness to it. Continuation-passing in
      ;; Scheme is explicit passing of return addresses as if they
      ;; were ordinary procedures. This works because Scheme requires
      ;; tail calls be proper.
      ;;
      ;; Now suppose we put an identity procedure at the front of each
      ;; continuation. Except perhaps for execution speed, etc., this
      ;; changes nothing. Then we regroup. We move each of the
      ;; identity procedures to the back of the calling procedure. We
      ;; have just turned continuation-passing style into the thrush
      ;; combinator. Indeed, I think this is a theoretical definition
      ;; of the thrush combinator.
      ;;
      ;; Therefore, where it is more convenient, we can implement
      ;; continuation-passing as the thrush combinator, and vice
      ;; versa.
      ;;
      ;; And so on.
      ;;
      (syntax-rules ()
        ((¶ () k val*)
         (k . val*))
        ((¶ (f . f*) k val*)
         (lambda-cps-syntax~>-aux
          f* k ((f (lambda v* (apply values v*)) . val*))))))

;;;-------------------------------------------------------------------

    (define-syntax expand-thrush*-syntax
      (syntax-rules (thrush*-syntax σ~>*)

        ((¶ ((thrush*-syntax a ...) b ...))
         (let-syntax ((tmp (thrush*-syntax a ...)))
           (tmp b ...)))

        ((¶ ((σ~>* a ...) b ...))
         (let-syntax ((tmp (σ~>* a ...)))
           (tmp b ...)))

        ((¶ (other b ...))
         (other b ...))

        ))

    (define-syntax expandσ~>*
      (syntax-rules ()
        ((¶ (a ...))
         (expand-thrush*-syntax (a ...)))))

    (define-syntax expand-cps-syntax~>*
      (syntax-rules (lambda-cps-syntax~>
                     λcpsσ~> cps-syntax~>* cpsσ~>*)

        ((¶ ((cps-syntax~>* k a ...) b ...))
         (let-syntax ((tmp (cps-syntax~>* k a ...)))
           (expand-cps-syntax~>*-aux (tmp) (b ...))))

        ((¶ ((cpsσ~>* k a ...) b ...))
         (let-syntax ((tmp (cpsσ~>* k a ...)))
           (expand-cps-syntax~>*-aux (tmp) (b ...))))

        ((¶ (other b ...))
         (expand-cps-syntax~>*-aux (other) (b ...)))
        ))

    (define-syntax expand-cps-syntax~>*-aux
      (syntax-rules (cps-syntax cpsσ lambda-cps-syntax~> λcpsσ~>)

        ((¶ (op a ...) ())
         (op a ...))

        ((¶ (op a ...) ((cps-syntax obj) b ...))
         (let-syntax ((tmp (cps-syntax obj)))
           (expand-cps-syntax~>*-aux
            (op a ... tmp) (b ...))))

        ((¶ (op a ...) ((cpsσ obj) b ...))
         (let-syntax ((tmp (cpsσ obj)))
           (expand-cps-syntax~>*-aux
            (op a ... tmp) (b ...))))

        ((¶ (op a ...) ((lambda-cps-syntax~> b ...) c ...))
         (expand-cps-syntax~>*-aux
          (op a ...) (b ... c ...)))

        ((¶ (op a ...) ((λcpsσ~> b ...) c ...))
         (expand-cps-syntax~>*-aux
          (op a ...) (b ... c ...)))

        ((¶ (op a ...) (other b ...))
         (expand-cps-syntax~>*-aux (op a ... other) (b ...)))
        ))

    (define-syntax expand-cpsσ~>*
      (syntax-rules ()
        ((¶ (a ...))
         (expand-cps-syntax~>* (a ...)))))

    (define-syntax bind*
      (syntax-rules (=> thrush*-syntax σ~>* cps-syntax~>* cpsσ~>*)

        ((¶ () body ...)
         (begin (if #f #f) body ...))

        ((¶ ((((thrush*-syntax a ...) b ...) => name ...)
             binding ...)
            body ...)
         (let-values (((name ...) (expand-thrush*-syntax
                                   ((thrush*-syntax a ...) b ...))))
           (bind* (binding ...) body ...)))

        ((¶ ((((σ~>* a ...) b ...) => name ...) binding ...)
            body ...)
         (let-values (((name ...) (expandσ~>* ((σ~>* a ...) b ...))))
           (bind* (binding ...) body ...)))

        ((¶ ((((cps-syntax~>* a ...) b ...) => name ...) binding ...)
            body ...)
         (let-values
             (((name ...)
               (call/cc
                (lambda (k1)
                  (expand-cps-syntax~>*
                   ((cps-syntax~>* k1 a ...) b ...))))))
           (bind* (binding ...) body ...)))

        ((¶ ((((cpsσ~>* a ...) b ...) => name ...) binding ...)
            body ...)
         (let-values
             (((name ...)
               (call/cc
                (lambda (k1)
                  (expand-cpsσ~>* ((cpsσ~>* k1 a ...) b ...))))))
           (bind* (binding ...) body ...)))

        ((¶ ((other => name ...) binding ...) body ...)
         (let-values (((name ...) (other)))
           (bind* (binding ...) body ...)))

        ))

;;;-------------------------------------------------------------------
;;;
;;; Branching for continuation-passing style.
;;;

    (define-syntax lambda-if
      (syntax-rules () ((¶ kt kf) (lambda (x) (if x kt kf)))))

    (define-syntax λif
      (syntax-rules () ((¶ kt kf) (lambda (x) (if x kt kf)))))

;;;-------------------------------------------------------------------

    (define-syntax alternatives
      ;;
      ;; An analog of Icon’s ‘|’ and ‘every’ operators.
      ;;
      ;; For example,
      ;;
      ;;     (define write-args
      ;;       (lambda args
      ;;         (write args)
      ;;         (newline)))
      ;;
      ;;     (alternatives
      ;;      (1 2 3 4 5)
      ;;      (λcps~> (cps +) (cps write-args))
      ;;      (λcps~> (cps -) (cps write-args))
      ;;      (λcps~> (cps *) (cps write-args))
      ;;      (λcps~> (cps /) (cps write-args)))
      ;;
      ;; with output
      ;;
      ;;     (15)
      ;;     (-13)
      ;;     (120)
      ;;     (1/120)
      ;;
      (syntax-rules ()
        ((¶ arg* f1 ...)
         (let ()
           (define-syntax call-f
             (syntax-rules ()
               ((µ f . a*)
                (call/cc
                 (lambda (k^)
                   (f k^ . a*))))))
           (if #f #f)
           (call-f f1 . arg*)
           ...))))

    (define-cps-syntax cps-alternatives
      alternatives)

;;;---------------------------------------------------------------------

    ))

;;; local variables:
;;; coding: utf-8
;;; end:

