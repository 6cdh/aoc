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
  (values seed (string->number password-start) (string->number password-length)))

(define (extract-password seed start len)
  (list->string
    (for/list ([i (in-range start (+ start len))])
      (i-th-char seed i))))

;; Use 1-based index: step s writes strings in [s, 2s - 1] in reverse,
;; then append as substring [n + T(s - 1) + 1, n + T(s)], T(s) is
;; (added-after-step s) below.
(define (i-th-char seed i)
  (define n (string-length seed))
  (cond
    [(<= i n) (string-ref seed (sub1 i))]
    [else
     (define added (- i n))
     (define s (how-many-steps-to-cover added))
     (define offset (- (added-after-step s) added))
     (i-th-char seed (+ s offset))]))

;; T(s) = s(s + 1) / 2
(define (added-after-step s)
  (infix (s + 1) * s quotient 2))

;; Smallest s with T(s - 1) < k <= T(s):
;; => s(s - 1)/2 < k <= s(s + 1)/2
;; => s(s - 1)/2 <= k - 1 < s(s + 1)/2
;; multiply by 8, then add 1:
;; => (2s - 1)^2 <= 8k - 7 < (2s + 1)^2
;; => 2s - 1 <= sqrt(8k - 7) < 2s + 1
;; => 2s <= sqrt(8k - 7) + 1 < 2s + 2
;; => s <= (sqrt(8k - 7) + 1) / 2 < s + 1
(define (how-many-steps-to-cover k)
  (infix ((integer-sqrt (infix 8 * k - 7)) + 1) quotient 2))

