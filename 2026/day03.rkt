#lang racket/base

(require "lib.rkt"
         "grid.rkt"
         racket/port
         racket/performance-hint)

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

    ;; (r-side, c1) +-----+ (r-side, c2)
    ;;              |     |
    ;;              |     |
    ;;      (r, c1) +-----+ (r, c2)
    (for*/sum ([(c1 c2) (in-pairs tree-cols)]
               [side (in-value (- c2 c1))]
               #:when (<= side r))
      (if (and (tree? grid (- r side) c1)
               (tree? grid (- r side) c2))
          1
          0))))

(begin-encourage-inline
  (define tree?
    (case-lambda
      [(grid r c) (eq? #\# (grid-ref/rc grid r c))]
      [(grid pos) (eq? #\# (grid-ref grid pos #f))]
      [(ch) (eq? #\# ch)])))

(define (part2)
  (define grid (rows->grid (port->lines)))
  (define trees
    (for/vector ([(pos ch) (in-grid grid)]
                 #:when (tree? ch))
      pos))

  ;;        t3 (t1 + edge)
  ;;      /   \
  ;;    /      t4 (t2 + edge)
  ;;  t1      /
  ;;    \   /
  ;;     t2
  (for/sum ([(t1 t2) (in-pairs trees)]
            #:when (< (Vec2-col t1) (Vec2-col t2)))
    (define edge (vec2-turn-right (vec2- t1 t2)))
    (if (and (tree? grid (vec2+ t1 edge))
             (tree? grid (vec2+ t2 edge)))
        1
        0)))

