#lang curly-fn racket
(require srfi/9)

(define-syntax cont.let
  (syntax-rules ()
    ((cont.let ()
               expression)
     expression)
    ((cont.let ((name initialization)
                (names initializations) ...)
               expression)
     (cont.impure initialization
                  (λ (name)
                    (cont.let ((names initializations) ...)
                              expression))))))

(define (cont.pure value)
  (λ (continuation)
    (continuation value)))

(define (cont.impure expression procedure)
  (λ (continuation)
    (expression (λ (value)
                  (let ((expression (procedure value)))
                    (expression continuation))))))

(define (cont.reset expression)
  (λ (continuation)
    (continuation (expression identity))))

(define (cont.shift procedure)
  (λ (continuation)
    (let ((expression (procedure continuation)))
      (expression identity))))

(define (cont.run expression)
  (expression identity))

(define program
  (cont.let ((value (cont.reset
                     (cont.let ((value-0 (cont.shift (λ (k) (cont.pure (k 1)))))
                                (value-1 (cont.shift (λ (k) (cont.pure (k 2))))))
                               (cont.pure (+ value-0 value-1))))))
            (cont.pure (+ 3 value))))

(display (cont.run program))
(newline)

