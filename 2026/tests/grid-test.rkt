#lang racket/base

(require rackunit
         "../grid.rkt")

(test-case "Vec2 arithmetic, movement, and rotation laws"
  (define a (Vec2 1 -2))
  (define b (Vec2 -3 5))
  (check-equal? (vec2+ a b) (Vec2 -2 3))
  (check-equal? (vec2- (vec2+ a b) b) a)
  (check-equal? (vec2-map * a b) (Vec2 -3 -10))
  (check-equal? (vec2-move (Vec2 3 4) DIR-DOWN 0) (Vec2 3 4))
  (check-equal? (vec2-move (Vec2 3 4) DIR-LEFT -2) (Vec2 3 6))

  (define v (Vec2 2 5))
  (check-equal? (vec2-turn v 2) (Vec2 -2 -5))
  (check-equal? (vec2-turn v 3) (Vec2 -5 2))
  (check-equal? (vec2-turn v -1) (Vec2 -5 2))
  (check-equal? (vec2-turn v 4) v)
  (check-equal? (vec2-turn-left (vec2-turn-right v 3) 3) v)
  (check-equal? (for/list ([k (in-range 4)])
                  (vec2-turn-right DIR-UP k))
                DIR4))

(test-case "Grid construction, row isolation, and bounds"
  (define g (make-grid 2 3 0))
  (grid-set! g (Vec2 0 0) 9)
  (check-equal? (grid-ref g (Vec2 1 0)) 0)

  (grid-set/rc! g 1 2 7)
  (check-equal? (grid-ref/rc g 1 2) 7)

  (define rg (rows->grid '("abc" "def")))
  (check-equal? (list (Grid-rows rg) (Grid-cols rg) (grid-ref rg (Vec2 1 2))) '(2 3 #\f))
  (check-exn exn:fail:contract? (lambda () (rows->grid '())))

  (for ([p (in-list (list (Vec2 0 0) (Vec2 1 2)))])
    (check-true (grid-in-bounds? rg p)))
  (for ([p (in-list (list (Vec2 -1 0) (Vec2 2 0) (Vec2 0 -1) (Vec2 0 3)))])
    (check-false (grid-in-bounds? rg p))
    (check-equal? (grid-ref rg p 'out) 'out))

  (check-equal? (grid-ref rg (Vec2 0 1) 'out) #\b)
  (check-equal? (grid-ref/rc rg 0 1 'out) #\b)
  (check-equal? (grid-ref/rc rg 2 0 'out) 'out)
  (check-true (grid-in-bounds/rc? rg 1 2))
  (check-false (grid-in-bounds/rc? rg 2 0)))

(test-case "in-grid fast path, runtime fallback, and empty shapes"
  (define g (rows->grid '("abc" "def")))
  (define fast
    (for/list ([(p ch) (in-grid g)])
      (cons p ch)))
  (define seq (in-grid g))
  (check-equal? fast
                (list (cons (Vec2 0 0) #\a) (cons (Vec2 0 1) #\b) (cons (Vec2 0 2) #\c)
                      (cons (Vec2 1 0) #\d) (cons (Vec2 1 1) #\e) (cons (Vec2 1 2) #\f)))
  (check-equal? (for/list ([(p ch) seq])
                  (cons p ch))
                fast)

  (for ([empty-g (in-list (list (make-grid 0 0 #\.) (make-grid 0 3 #\.) (make-grid 2 0 #\.)))])
    (check-equal? (for/list ([(p ch) (in-grid empty-g)])
                    ch)
                  '())
    (define empty-seq (in-grid empty-g))
    (check-equal? (for/list ([(p ch) empty-seq])
                    ch)
                  '())))
