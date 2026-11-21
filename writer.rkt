#lang curly-fn racket
(require racket/control)
(require racket-utilities-njb/utilities-dev)

(struct Writer-pair (value log)
  #:transparent
  #:methods gen:custom-write
  [(define (write-proc data port mode)
     (fprintf port "value=~s; log=~s" (Writer-pair-value data) (Writer-pair-log data)))])


(define (make-Writer-pair value log)
  (Writer-pair value log))


(define (Writer-return v) (Writer-pair v '()))


(define-syntax-rule (with-output-capture expr ...)
  (let ()
    (define old-output-port (current-output-port))
    (current-output-port (open-output-string))

    (define value (let () expr ...))
    (define str (get-output-string (current-output-port)))
    (current-output-port old-output-port)
    (Writer-pair value str)))


(define (Writer-bind m f)
  (~> m
      (match-λ ((Writer-pair mval mlog)
                (Writer-pair (f mval) mlog)))
      
      (match-λ ((Writer-pair (Writer-pair mval mlog2) mlog1)
                (Writer-pair mval (cons mlog1 mlog2))))
      !))


(define-syntax-rule (Writer exprs ...)
  (reset (let () exprs ...)))

(define-syntax-rule (Writer-bind* expr)
  (shift k
         (Writer-bind (with-output-capture expr)
                      k)))

(define (add5 x i)
  (printf "Add 5 to ~a (i=~a)." x i)
  (define newx (+ 5 x))
  (printf " New=~a." newx)
  newx)

;(define 

(define-namespace-anchor nsa)
(define ns (namespace-anchor->namespace nsa))

;; testing...................
(module+ main
  
  (define results
    (Writer
     
     (define init 0)

     ;; (define (Writer-bind** expr)
     ;;  (shift k (Writer-bind (with-output-capture expr) k)))

     (let* ((a (Writer-bind* (add5 init 0)))
            (a (Writer-bind* (add5 a 1)))
            (a (Writer-bind* (add5 a 2)))
            (a (Writer-bind* (add5 a 3))))

       (Writer-return a))))


  (display "results:\n")
  (pretty-print results)
  (display "done\n")

  (eval `(define results ,results) ns))

  