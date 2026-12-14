#lang racket
(require racket/control (for-syntax syntax/parse))

(struct monad (return bind))

(define Continue
        (monad (λ (x) (λ (k) (k x)))
               (λ (m f) (λ ((k identity)) (m (λ (x) ((f x) k)))))))

(define Cont-abort const)

(define (Cont-run m . ks)
  (m (apply compose
            (reverse
             (map (λ (k)
                    (if (procedure? k) k (const k)))
                  ks)))))

(define (Cont-call/cc f)
  (λ (k)
    ((f (λ (x) (const (k x)))) k)))

(match-define (monad Cont-return Cont-bind) Continue)

 (define-syntax-rule (Cont-bind! prev)
   (shift k (Cont-bind prev k)))

;;;;;;;;;;;;;;

(define Identity
        (monad values (λ (m f) (f m))))
  
(define Maybe
        (monad (λ (x) (list 'just x))
               (λ (m f) (if (eq? m 'nothing) 'nothing (f (cadr m))))))
  
(define Result
        (monad (λ (x) (cons 'ok x))
               (λ (m f) (if (eq? (car m) 'ok) (f (cdr m)) m))))

;;;;;;;;;;;;;
 
(define-syntax mdo    (make-rename-transformer (syntax reset)))

(define computation
        (let ()
          (mdo
           (define x (Cont-bind! (Cont-return 3)))
           (define y (Cont-bind! (Cont-return (+ x 6))))
           (define z (Cont-bind! (Cont-return (* y 3.14))))

           (Cont-return (+ x y z)))))

(define pretty-print-with-foo (curry printf "Foo... ~A Foo again...~%"))

(Cont-run computation pretty-print-with-foo)
