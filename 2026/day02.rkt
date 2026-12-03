#lang racket/base

(require "lib.rkt")

(provide part1 part2)

(define (part1)
  (define instructions (string->list (read-line)))
  (total-distance instructions))

(define (total-distance instructions)
  (for/sum ([prev (in-list (cons #\r instructions))]
            [cur (in-list instructions)])
    (hash-ref jump-table (cons prev cur))))

(define jump-table
  (let ([colors "roygbvroygbv"])
    (for*/hash ([j (in-range (string-length colors))]
                [i (in-range j)])
      (values (cons (string-ref colors i) (string-ref colors j))
              (- j i)))))

(define (part2)
  (define freq (frequencies (read-line)))
  (define best-instructions
    (for*/list ([c "rvbgyo"]
                [_ (in-range (hash-ref freq c 0))])
      c))
  (total-distance best-instructions))

