#lang racket/base

(require "lib.rkt")

(provide part1 part2)

(define colors (string->list "roygbv"))
(define start #\r)

(define (part1)
  (define instructions (string->list (read-line)))
  (total-distance instructions))

(define (total-distance instructions)
  (for/sum ([prev (in-list (cons start instructions))]
            [cur (in-list instructions)])
    (hash-ref jump-table (cons prev cur))))

(define jump-table
  (let ([colors2x (append colors colors)])
    (for*/hash ([j (in-range (length colors2x))]
                [i (in-range j)])
      (values (cons (list-ref colors2x i) (list-ref colors2x j))
              (- j i)))))

(define (part2)
  (define freq (frequencies (read-line)))
  (define best-order (rotate-right 1 (reverse colors)))
  (define best-instructions
    (for*/list ([c best-order]
                [_ (in-range (hash-ref freq c 0))])
      c))
  (total-distance best-instructions))

