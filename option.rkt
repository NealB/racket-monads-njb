#lang racket
(require racket/control)
;(require "../racket-utilities/utilities-dev.rkt")
(require racket-monads-njb/pipe racket-utilities-njb/utilities-dev)
(require (for-syntax syntax/parse))

(provide Some Error Option-return Option-bind Option-return* wrap-exception)

(struct Some (x)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc data port mode)
     (fprintf port "Some ~a" (Some-x data)))])

(struct Error (msg)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc data port mode)
     (fprintf port "Error: ~s" (Error-msg data)))])

(define (quotient-option x y)
  (Some (quotient x y)))

(define Option-return Some)

(define (Option-bind m f)
  (match m
    [(Some x) (f x)]
    [(Error _) m]))

(define-syntax-rule (Option-return* ((vname vexpr) ...) exprs ...)
  (reset (let ((vname vexpr) ...) exprs ...)))


(define (wrap-exception thunk)
  (with-handlers
      ((exn? (λ (e) (Error (exn-message e)))))
    (thunk)))

(define-syntax-rule (Option-let! expr)
  (shift k (Option-bind expr k)))


(define-namespace-anchor nsa)
(define ns (namespace-anchor->namespace nsa))

;; testing...................
(module+ main
  (define results1
    (Option-return*
     ((a 8000))

     (define fvalue
       (for/fold ((acc #f))
                 ((divisor (in-list '(1 5 1 7 3))))
         (Option-let! (wrap-exception (thapply quotient-option a divisor)))))

     (Option-return fvalue)))
  
  
  (printf "~%Return from Option: results = ~a~%" results1)

  (eval `(define results ,results1) ns))

