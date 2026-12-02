#lang curly-fn racket
(require racket/control)
(require racket-utilities-njb/utilities-dev)
(require (for-syntax syntax/parse))


(define (procedurize el)
  (if (procedure? el)
      el
      (const el)))


(struct Pipe-pair (state value)
  #:prefab)


(define (Pipe-return value) #{Pipe-pair % value})

(define (Pipe-bind ma func)
  (~> ma
      (match-λ ((Pipe-pair new-state value) ((func value) new-state)))))


(define Pipe-get #{Pipe-pair % %})
(define Pipe-put #{Pipe-pair % #f})

(define (Pipe-fmap ma func)
  #{match-let (((Pipe-pair newS value) (ma %)))
     (Pipe-pair newS (func value))})


(define (Pipe-map-state ma func)
  #{match-let (((Pipe-pair newS value) (ma %)))
     (Pipe-pair (func newS) value)})

(define (Pipe-modify func)
  #{let ((next-s (func %)))
     (Pipe-pair next-s next-s)})


(define-syntax ~>>
  (syntax-rules (! !>)

    [(_ arg !> out-var)
     (define out-var ((~> arg)))]

    [(_ arg !)
     ((~> arg))]

    [(_ arg1 ! arg2 ...)
     (~> arg1 ! arg2 ...)]

    [(_ arg1 arg2 arg3 ...)
     (~> (~>fn arg1 arg2) arg3 ...)]

    [(_ arg ...)
     (~>fn arg ...)]
    ))

(define-namespace-anchor nsa)
(define ns (namespace-anchor->namespace nsa))

(~> 12
    (curry * 11)
    !> res)

;; testing...................
(module+ main
  
  (define results (~>! #f (~>> 5
                               add1
                               (curry * 100)
                               (curry + 55))))


  (display "results: ")
  (pretty-print results)
  (display "done\n")

  (eval `(define results ,results) ns))

(provide ~>>)

(define-syntax (seq-test stx)
       (syntax-parse stx
         ((seq-test (~seq key:keyword value:expr) ...)
          (with-syntax ([(arg ...)
                         (apply append
                                (map list
                                     (syntax->list #'((keyword->symbol (quote key)) ...))
                                     (syntax->list #'(value ...))))])
            #'(hash arg ...)))))
   
 
