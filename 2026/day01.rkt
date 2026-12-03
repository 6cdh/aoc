#lang racket/base

(require "lib.rkt")

(provide part1 part2)

(define (part1)
  (apply * (hash-top-k 3 (frequencies (read-numbers)) >)))

(define (part2)
  (apply * (hash-top-k 3 (frequencies (read-numbers)) <)))
