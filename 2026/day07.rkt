#lang racket/base

(require "lib.rkt"
         racket/match)

(provide part1 part2)

;; Solve system of linear equations: Gauss-Jordan elimination

(define (part1)
  (solve! (read-rows) "SHOVEL"))

(define (part2)
  (solve! (read-rows) "X"))

(struct Row (coeffs x y) #:transparent #:authentic #:sealed)

(define (row-ref row var)
  (hash-ref (Row-coeffs row) var 0))

;; return new row that is row / c
(define (row-div row c)
  (define coeffs
    (for/hash ([(var val) (in-hash (Row-coeffs row))])
      (values var (/ val c))))
  (Row coeffs (/ (Row-x row) c) (/ (Row-y row) c)))

;; return new row that is row - c * row2
(define (row-eliminate r1 c r2)
  (define coeffs
    (for/fold ([acc (Row-coeffs r1)])
              ([(var val) (in-hash (Row-coeffs r2))])
      (define new-val (- (hash-ref acc var 0) (* c val)))
      (if (zero? new-val)
          (hash-remove acc var)
          (hash-set acc var new-val))))
  (Row coeffs
       (- (Row-x r1) (* c (Row-x r2)))
       (- (Row-y r1) (* c (Row-y r2)))))

(define (read-rows)
  (for/vector ([line (in-lines)])
    (match line
      [(pregexp #px"^(.+) is at (.+),(.+)$" (list _ var px py))
       (Row (hash var 1)
            (string->number/strict px)
            (string->number/strict py))]
      [(pregexp #px"^(.+) is (.+),(.+) from (.+)$" (list _ var1 dx dy var2))
       (Row (hash var1 1 var2 -1)
            (string->number/strict dx)
            (string->number/strict dy))]
      [(pregexp #px"^(.+) is between (.+) and (.+)$" (list _ var1 var2 var3))
       (Row (hash var1 2 var2 -1 var3 -1) 0 0)])))

;; Reduced Row Echelon Form (RREF).
;;
;; Column version (school version) RREF mental model:
;; For each variable A, B, C, ... in order, search for an equation
;; that contains it, swap that equation into the next slot,
;; and eliminate the variable everywhere else.
;;
;; Row version (implemented here) RREF mental model:
;; For each equation R0, R1, R2, ... in order, pick any variable
;; that's inside it, solve that equation for it, and
;; eliminate it everywhere else.
;;
;; Row version is better for this problem (sparse system). But NOT
;; always better everywhere.
(define (rref! rows)
  (define n (vector-length rows))
  (for ([pivot-i (in-range n)])
    (define row (vector-ref rows pivot-i))
    (for/first ([(pivot-var pivot-coeff) (in-hash (Row-coeffs row))])
      (define pivot (row-div row pivot-coeff))
      (vector-set! rows pivot-i pivot)
      (for ([i (in-range n)]
            #:unless (= i pivot-i)
            #:do [(define other (vector-ref rows i))
                  (define coeff (row-ref other pivot-var))]
            #:unless (zero? coeff))
        (vector-set! rows i (row-eliminate other coeff pivot))))))

(define (solve! rows target)
  (rref! rows)
  (define target-coeffs (hash target 1))
  (define row
    (for/first ([r (in-vector rows)]
                #:when (equal? (Row-coeffs r) target-coeffs))
      r))
  (format "~a,~a" (Row-x row) (Row-y row)))

