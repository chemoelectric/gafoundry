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

(define-library (gafoundry-lib gacalc)

  (import (scheme base)
          (scheme eval)
          (scheme file)
          (scheme process-context)
          (scheme read)
          (scheme write)
          (only (srfi 1)
                append! every proper-list?)
          (srfi 37)
          (gafoundry-lib version)
          (gafoundry-lib ga-fundamentals)
          (gafoundry-lib format)
          (gafoundry-lib uc-string)
          (gafoundry-lib define-record-factory)
          (gafoundry-lib parameters))

  (export gacalc)

  (begin

;;;---------------------------------------------------------------------

    (define-record-factory <seed>

      (predicate> seed?)

      (constructor> initial-seed
                    (lambda (construct)
                      (lambda ()
                        (construct (list) ; positionals
                                   #f     ; gaspec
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

      (getter> 2 get-gaspec)
      (setter> 2 set-gaspec!)
      )

    (define (usage-handler exit-status)
      (format #t "FIXME~&") ;;;;;; FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
      (exit exit-status))

    (define options
      (list
       (option
        '(#\s "specification" "spec" "gaspec") #t #f
        (lambda (opt name arg seed)
          (set-gaspec! seed arg)
          seed))
       (option
        '("help") #f #f
        (lambda (opt name arg seed)
          (usage-handler 0)))
       (option
        '("version") #f #f
        (lambda (opt name arg seed)
          (show-version-and-exit 0)))
       ))

    (define (suggest-help display-message)
      (let ((port (current-error-port))
            (progname (car (command-line))))
        (display-message progname port)
        (format port "Try “~a” --help' for more information.~&"
                progname)
        (exit 1)))

    (define (parse-arguments arguments)
      (define (handle-unknown-option opt name arg seed)
        (suggest-help
         (lambda (progname port)
           (format port "~a: unrecognized option: ~a~&"
                   progname name))))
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

    (define (gacalc . arguments)
      (guard (exc (else (exception-handler exc)))
        (let* ((seed (parse-arguments arguments))
               (positionals (get-positionals seed))
               (gaspec-filename (get-gaspec seed)))
          (unless gaspec-filename
            (suggest-help
             (lambda (progname port)
               (format port "~a: gaspec not given~&" progname))))
          (let*-values
              (((gaspec)
                (with-input-from-file gaspec-filename read))
               ((basis metrics)
                (gaspec->basis-vectors+metrics gaspec)))
            (parameterize ((current-basis-vectors basis))
              (let* ((mv_t (make-mv-type "mv_t" #t))
;;;;                     (v (make-mv mv_t)))
                     (v (alist->mv mv_t '((e1 4) (e2 5) (e3 6)
                                          (e2^e1 7)))))
                (mv-blade-set! v "e1^e3^ni^no^e2" 1)
                (mv-blade-set! v "scalar" -3)
                (mv-blade-set! v "e1^e3^ni" -1)
                (mv-blade-set! v "e1^e3" 7)
                ;;(mv-blade-set! v "e1^e3^ni" 0)
                ;;(mv-blade-set! v "scalar" 0)
                ;;(mv-blade-set! v "e1^e3" 0)
                (mv-blade-set! v "e1^no" 0)
                (format #t "~Y" (mv->string v))
                (format #t "~Y" (map (lambda (x) `(,(number->string (car x) 2) ,(cadr x))) (mv->alist v)))
                ))))))

;;;;;;(format #t "~Y~Y" (map uc-string->string (basis-vectors->list basis)) metrics))))))

;;;---------------------------------------------------------------------

    ))
