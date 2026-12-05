#lang racket/base

(require rackunit
         "../grid.rkt")

(test-case "Vec2 arithmetic and movement"
  (check-equal? (vec2+ (Vec2 1 -2) (Vec2 -3 5)) (Vec2 -2 3))
  (check-equal? (vec2- (Vec2 1 -2) (Vec2 -3 5)) (Vec2 4 -7))
  (check-equal? (vec2-map * (Vec2 2 -3) (Vec2 -4 5)) (Vec2 -8 -15))

  (check-equal? (vec2-move (Vec2 3 4) DIR-UP) (Vec2 2 4))
  (check-equal? (vec2-move (Vec2 3 4) DIR-RIGHT 3) (Vec2 3 7))
  (check-equal? (vec2-move (Vec2 3 4) DIR-DOWN 0) (Vec2 3 4))
  (check-equal? (vec2-move (Vec2 3 4) DIR-LEFT -2) (Vec2 3 6)))

(test-case "Vec2 rotation and cardinal directions"
  (define v (Vec2 2 5))
  (check-equal? (vec2-turn v 0) (Vec2 2 5))
  (check-equal? (vec2-turn v 1) (Vec2 5 -2))
  (check-equal? (vec2-turn v 2) (Vec2 -2 -5))
  (check-equal? (vec2-turn v 3) (Vec2 -5 2))
  (check-equal? (vec2-turn v 4) (Vec2 2 5))
  (check-equal? (vec2-turn v -1) (Vec2 -5 2))
  (check-equal? (vec2-turn v -5) (Vec2 -5 2))

  (check-equal? (vec2-turn-right DIR-UP) DIR-RIGHT)
  (check-equal? (vec2-turn-right DIR-RIGHT) DIR-DOWN)
  (check-equal? (vec2-turn-right DIR-DOWN) DIR-LEFT)
  (check-equal? (vec2-turn-right DIR-LEFT) DIR-UP)
  (check-equal? (vec2-turn-right DIR-UP 2) DIR-DOWN)

  (check-equal? (vec2-turn-left DIR-UP) DIR-LEFT)
  (check-equal? (vec2-turn-left DIR-LEFT) DIR-DOWN)
  (check-equal? (vec2-turn-left DIR-DOWN) DIR-RIGHT)
  (check-equal? (vec2-turn-left DIR-RIGHT) DIR-UP)
  (check-equal? (vec2-turn-left DIR-UP 2) DIR-DOWN)

  (check-equal? DIR4 (list DIR-UP DIR-RIGHT DIR-DOWN DIR-LEFT)))

(test-case "Grid construction and mutation"
  (define g (make-grid 2 3 0))
  (check-equal? (Grid-rows g) 2)
  (check-equal? (Grid-cols g) 3)
  (check-equal? (grid-ref g (Vec2 1 0)) 0)

  (grid-set! g (Vec2 0 0) 9)
  (check-equal? (grid-ref g (Vec2 0 0)) 9)
  (check-equal? (grid-ref g (Vec2 1 0)) 0)

  (grid-set/rc! g 1 2 7)
  (check-equal? (grid-ref/rc g 1 2) 7)
  (check-equal? (grid-ref g (Vec2 1 2)) 7)

  (define rg (rows->grid '("abc" "def")))
  (check-equal? (Grid-rows rg) 2)
  (check-equal? (Grid-cols rg) 3)
  (check-equal? (grid-ref rg (Vec2 1 2)) #\f)

  (check-exn exn:fail:contract?
             (lambda () (rows->grid '()))))

(test-case "Grid bounds checking and default fallback"
  (define g (rows->grid '("abc" "def")))

  (for ([p (in-list (list (Vec2 0 0) (Vec2 0 2) (Vec2 1 0) (Vec2 1 2)))])
    (check-true (grid-in-bounds? g p))
    (check-true (grid-in-bounds/rc? g (Vec2-row p) (Vec2-col p))))

  (for ([p (in-list (list (Vec2 -1 0) (Vec2 2 0) (Vec2 0 -1) (Vec2 0 3)))])
    (check-false (grid-in-bounds? g p))
    (check-false (grid-in-bounds/rc? g (Vec2-row p) (Vec2-col p)))
    (check-equal? (grid-ref g p 'out) 'out)
    (check-equal? (grid-ref/rc g (Vec2-row p) (Vec2-col p) 'out) 'out))

  (check-equal? (grid-ref g (Vec2 0 1) 'out) #\b)
  (check-equal? (grid-ref/rc g 0 1 'out) #\b))

(test-case "in-grid fast path, fallback, and empty grids"
  (define g (rows->grid '("abc" "def")))
  (define expected
    (list (cons (Vec2 0 0) #\a)
          (cons (Vec2 0 1) #\b)
          (cons (Vec2 0 2) #\c)
          (cons (Vec2 1 0) #\d)
          (cons (Vec2 1 1) #\e)
          (cons (Vec2 1 2) #\f)))

  (check-equal? (for/list ([(p ch) (in-grid g)])
                  (cons p ch))
                expected)

  ;; Exercise the runtime sequence fallback (in-grid/proc)
  (define seq (in-grid g))
  (check-equal? (for/list ([(p ch) seq])
                  (cons p ch))
                expected)

  (for ([empty-g (in-list (list (make-grid 0 0 #\.)
                                (make-grid 0 3 #\.)
                                (make-grid 2 0 #\.)))])
    (check-equal? (for/list ([(p ch) (in-grid empty-g)])
                    (cons p ch))
                  '())
    (define empty-seq (in-grid empty-g))
    (check-equal? (for/list ([(p ch) empty-seq])
                    (cons p ch))
                  '())))
