#lang curly-fn racket
(require rackunit "pipe.rkt")

(check-equal? ((~>> 4)) 4)

