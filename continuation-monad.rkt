#lang racket
(require racket-monads-njb/macro-monads-def
         racket-utilities-njb/utilities-dev)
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

(define ((Cont-lift B) m) (λ (k) ((monad-bind B) m k)))

(define (ContT-run B m) (m (monad-return B)))

;;;;;;;;;;;;;
 

;(define inner-result (make-hash))
   
(define-aliases reset mdo
                Cont-bind! bind!
                Cont-return return
                Cont-run run!)
   
(define-syntax-rule (return-bind expr) (bind! (return expr)))
(define-syntax-rule (bind expr) (bind! expr))
   
(define result (make-parameter #f))
   
(define+ computation
  (mdo
   (letfine ((x (return-bind 3))
             (y (return-bind (+ x 6)))
             (z (return-bind (* y 3.14)))))
   (printf "x = ~a; y = ~a; z = ~a~%" x y z)
   
   (result (+ x y z))
   
   (return (result))))

(define pretty-print-with-foo (curry printf "Foo... ~A Foo again...~%"))

(run! computation pretty-print-with-foo)
   
;(display "result= ")
;(pretty-print (result))
