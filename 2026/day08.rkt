#lang racket/base

(require racket/match
         "lib.rkt")

(provide part1 part2)

(define (part1)
  (define-values (seed start len) (read-input))
  (extract-password seed start len))

(define (part2)
  (define-values (seed start len) (read-input))
  (extract-password seed (+ start #e1e14) len))

(define (read-input)
  (match-define (pregexp #px"Seed: (.+)" (list _ seed)) (read-line))
  (match-define (pregexp #px"Password start: (.+)" (list _ password-start)) (read-line))
  (match-define (pregexp #px"Password length: (.+)" (list _ password-length)) (read-line))
  (values seed
          (sub1 (string->number password-start))
          (string->number password-length)))

(define (extract-password seed start len)
  (list->string
    (for/list ([i (in-range start (+ start len))])
      (char-at seed i))))

;; Step s appends s characters in reverse from [s - 1, 2s - 2]
(define (char-at seed i)
  (define n (string-length seed))
  (cond [(< i n) (string-ref seed i)]
        [else
         (define sqrt_b^2-4ac (integer-sqrt (infix i - n * 8 + 1)))
         (define step (infix 1 + sqrt_b^2-4ac quotient 2))
         (define step-start-pos (length-after-steps (sub1 step) n))
         (define offset (- i step-start-pos))
         (char-at seed (infix step + step - 2 - offset))]))

(define (length-after-steps step seed-size)
  (infix (infix step + 1) * step quotient 2 + seed-size))

