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
 

#|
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
   
   ;(run! computation (thunk* (displayln "foo"))) ; (hash 'foo "bar") pretty-print)
   
   (display "result= ")
   (pretty-print (result))
 |#

(define Eval-ask
  (λ (env)
    (Success env)))

(define (Eval-local f m)
  (λ (env)
    (m (f env))))

(define (Eval-lookup name)
  (λ (env)
    (if (hash-has-key? env name)
        (Success (hash-ref env name))
        (Failure (format "Unbound variable: ~a" name)))))

(define (Eval-with-binding name value m)
  (Eval-local
   (λ (env)
     (hash-set env name value))
   m))
(struct Success (value) #:transparent)
(struct Failure (message) #:transparent)

(define (Eval-return x)
  (λ (env)
    (Success x)))

(define (Eval-bind m f)
  (λ (env)
    (match (m env)
      [(Success x) ((f x) env)]
      [(Failure msg) (Failure msg)])))

(define (Eval-fmap f m)
  (Eval-bind m
    (λ (x)
      (Eval-return (f x)))))

(define (Eval-run m [env (hash)])
  (m env))

(define (Eval-fail msg)
  (λ (env)
    (Failure msg)))




; (define-syntax-rule (Eval-bind! expr) 
;   (shift k (Cont-bind expr k)))

(define-aliases reset mdo
                Eval-bind bind
                Eval-return return
                Eval-run run)

(define-syntax-rule (return-bind expr k) (bind (return expr) k))
(define-syntax-rule (bind* expr) (shift k (bind expr k)))
(define-syntax-rule (eval-local* expr) (shift k (Eval-local k expr)))

(define result (make-parameter #f))

(define env (hash 'x 14))

(define-namespace-anchor nsa)
(define ns (namespace-anchor->namespace nsa))

#;(define+ computation
  (mdo
   (letfine ((x (bind*  (return 3)))))
   (define newX (shift k (bind (Eval-local
                                (λ (_) (hash-set env 'x 100))
                                (return x))

                               k)))
   (letfine ((y (bind* (Eval-with-binding 'x 100 (return newX))))))
   (letfine ((x2 (bind* (Eval-lookup 'x)))))
   
   (printf "x = ~a~%" x)
   (printf "newX = ~a~%" newX)
   (printf "y = ~a~%" y)
   (printf "x2 = ~a~%" x2)

   (return (+ x x))))

(result
        (let* ((m (Eval-lookup 'x))
               (m (Eval-local (λ (env) (hash-set env 'x 100)) m))
               (m (Eval-local (λ (env) (hash-set env 'x '(* (hash-ref env x) 107))) m)))
          (printf "x == ~a~%" (hash-ref env 'x))
          (Eval-run m (hash 'x 5))))

;(result (run computation env))

(display "result-> ")
(pretty-print (result))

