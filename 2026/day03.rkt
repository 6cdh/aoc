#lang racket/base

(require "lib.rkt"
         "grid.rkt"
         racket/port
         racket/match)

(provide part1 part2)

(define (part1)
  (define grid (rows->grid (port->lines)))
  (define rows (Grid-rows grid))
  (define cols (Grid-cols grid))

  (for/sum ([r (in-range rows)])
    (define tree-cols
      (for/vector ([c (in-range cols)]
                   #:when (tree? grid r c))
        c))
    (for*/sum ([(c1 c2) (in-pairs tree-cols)]
               [n (in-value (- c2 c1))]
               #:when (<= n r))
      (if (and (tree? grid (- r n) c1)
               (tree? grid (- r n) c2))
          1
          0))))

(define (tree? grid r c)
  (eq? #\# (grid-ref grid r c)))

(define (part2)
  (define grid (rows->grid (port->lines)))
  (define rows (Grid-rows grid))
  (define cols (Grid-cols grid))

  (define trees
    (for*/vector ([r (in-range rows)]
                  [c (in-range cols)]
                  #:when (tree? grid r c))
      (cons r c)))

  (for/sum ([(t1 t2) (in-pairs trees)]
            #:when (< (cdr t1) (cdr t2)))
    (match-define (cons r1 c1) t1)
    (match-define (cons r2 c2) t2)
    (define dr (- r2 r1))
    (define dc (- c2 c1))
    (if (and (>= r1 dc)
             (< (+ c2 dr) cols)
             (tree? grid (- r1 dc) (+ c1 dr))
             (tree? grid (- r2 dc) (+ c2 dr)))
        1
        0)))

