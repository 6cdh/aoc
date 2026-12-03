#lang racket/base

(provide (struct-out Grid)
         make-grid
         rows->grid
         grid-ref
         grid-set!
         grid-in-bounds?)

(struct Grid
  (rows cols data)
  #:transparent
  #:authentic
  #:sealed)

(define (make-grid rows cols default)
  (Grid rows cols
        (for/vector ([_ (in-range rows)])
          (for/vector ([_ (in-range cols)])
            default))))

(define (rows->grid ss)
  (define data
    (for/vector ([row ss])
      (for/vector ([cell row])
        cell)))
  (when (= 0 (vector-length data))
    (raise-argument-error 'rows->grid "non empty" ss))
  (Grid (vector-length data)
        (vector-length (vector-ref data 0))
        data))

(define grid-ref
  (case-lambda
    [(g r c) (vector-ref (vector-ref (Grid-data g) r) c)]
    [(g r c default)
     (if (grid-in-bounds? g r c)
         (vector-ref (vector-ref (Grid-data g) r) c)
         default)]))

(define (grid-set! g r c v)
  (vector-set! (vector-ref (Grid-data g) r) c v))

(define (grid-in-bounds? g r c)
  (and (< -1 r (Grid-rows g))
       (< -1 c (Grid-cols g))))

