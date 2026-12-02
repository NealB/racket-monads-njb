#lang racket
(require racket/control)
(require racket-utilities-njb/utilities-dev)

(struct State-pair (state value)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc data port mode)
     (match-let (((State-pair state value) data))
     (fprintf port "State: ~a; Value: ~a" state value)))])


(define (State-return value)
  (λ (s) (State-pair s value)))

(define (State-bind ma func)
  (λ (state)
    (match-let* (((State-pair newState value) (ma state))
                 (mb (func value)))
      (mb newState))))


(define (State-run ma (initialState #f))
  (ma initialState))
   
(define (State-modify func)
  (λ (s)
    (let ((next-s (func s)))
      (State-pair next-s next-s))))

(provide State-pair
         State-bind State-return
         State-run State-modify)

