#lang racket/base

(require (for-syntax racket/base
                     syntax/parse)
         racket/performance-hint)

(provide (struct-out Vec2)
         vec2-map vec2+ vec2-
         vec2-move
         vec2-turn vec2-turn-left vec2-turn-right
         vec2-reverse

         DIR-UP DIR-RIGHT DIR-DOWN DIR-LEFT DIR4

         (struct-out Grid)
         make-grid
         rows->grid
         grid-ref grid-ref/rc
         grid-set! grid-set/rc!
         grid-in-bounds? grid-in-bounds/rc?
         in-grid)

(struct Vec2
  (row col)
  #:transparent
  #:authentic
  #:sealed)

(define DIR-UP (Vec2 -1 0))
(define DIR-RIGHT (Vec2 0 1))
(define DIR-DOWN (Vec2 1 0))
(define DIR-LEFT (Vec2 0 -1))
(define DIR4 (list DIR-UP DIR-RIGHT DIR-DOWN DIR-LEFT))

(define-inline (vec2-map op v1 v2)
  (Vec2 (op (Vec2-row v1) (Vec2-row v2))
        (op (Vec2-col v1) (Vec2-col v2))))

(define-inline (vec2+ v1 v2)
  (vec2-map + v1 v2))

(define-inline (vec2- v1 v2)
  (vec2-map - v1 v2))

(define-inline (vec2-move v dir [steps 1])
  (Vec2 (+ (Vec2-row v) (* (Vec2-row dir) steps))
        (+ (Vec2-col v) (* (Vec2-col dir) steps))))

(module+ test
  (require rackunit)

  (check-equal? (vec2-move (Vec2 3 4) DIR-UP) (Vec2 2 4))
  (check-equal? (vec2-move (Vec2 3 4) DIR-RIGHT 3) (Vec2 3 7)))

(define-inline (vec2-turn v steps)
  (case (modulo steps 4)
    [(0) v]
    [(1) (Vec2 (Vec2-col v) (- (Vec2-row v)))]
    [(2) (Vec2 (- (Vec2-row v)) (- (Vec2-col v)))]
    [(3) (Vec2 (- (Vec2-col v)) (Vec2-row v))]))

(define-inline (vec2-turn-right v [steps 1])
  (vec2-turn v steps))

(define-inline (vec2-turn-left v [steps 1])
  (vec2-turn v (- steps)))

(define-inline (vec2-reverse v)
  (Vec2 (- (Vec2-row v)) (- (Vec2-col v))))

(module+ test
  (check-equal? (vec2-turn-right DIR-UP) DIR-RIGHT)
  (check-equal? (vec2-turn-left DIR-UP) DIR-LEFT)
  (check-equal? (vec2-turn (Vec2 2 5) 1) (Vec2 5 -2)))

(struct Grid
  (rows cols data)
  #:transparent
  #:authentic
  #:sealed)

(define (make-grid rows cols default)
  (Grid rows cols
        (build-vector rows (lambda (_) (make-vector cols default)))))

(define (rows->grid rows)
  (define data
    (for/vector ([row rows])
      (for/vector ([cell row])
        cell)))
  (when (= 0 (vector-length data))
    (raise-argument-error 'rows->grid "non empty" rows))
  (Grid (vector-length data)
        (vector-length (vector-ref data 0))
        data))

(begin-encourage-inline
  (define grid-ref
    (case-lambda
      [(g p) (grid-ref/rc g (Vec2-row p) (Vec2-col p))]
      [(g p default) (grid-ref/rc g (Vec2-row p) (Vec2-col p) default)]))

  (define grid-ref/rc
    (case-lambda
      [(g r c) (vector-ref (vector-ref (Grid-data g) r) c)]
      [(g r c default)
       (if (grid-in-bounds/rc? g r c)
           (vector-ref (vector-ref (Grid-data g) r) c)
           default)])))

(define-inline (grid-set! g p v)
  (grid-set/rc! g (Vec2-row p) (Vec2-col p) v))

(define-inline (grid-set/rc! g r c v)
  (vector-set! (vector-ref (Grid-data g) r) c v))

(define-inline (grid-in-bounds? g p)
  (grid-in-bounds/rc? g (Vec2-row p) (Vec2-col p)))

(define-inline (grid-in-bounds/rc? g r c)
  (and (< -1 r (Grid-rows g))
       (< -1 c (Grid-cols g))))

(define-sequence-syntax in-grid
  (lambda () #'in-grid/proc)
  (lambda (stx)
    (syntax-parse stx
      [[(p:id v:id) (_ grid-expr:expr)]
       #'[(p v)
          (:do-in
            ([(data rows cols)
              (let ([g grid-expr])
                (values (Grid-data g) (Grid-rows g) (Grid-cols g)))])
            (void)
            ([r 0] [c 0])
            (and (< r rows) (< c cols))
            ([(p) (Vec2 r c)]
             [(v) (vector-ref (vector-ref data r) c)])
            #t
            #t
            [(if (< (+ c 1) cols) r (+ r 1))
             (if (< (+ c 1) cols) (+ c 1) 0)])]])))

(define (in-grid/proc g)
  (define data (Grid-data g))
  (define rows (Grid-rows g))
  (define cols (Grid-cols g))
  (define total (* rows cols))
  (make-do-sequence
    (lambda ()
      (values
        (lambda (idx)
          (define-values (r c) (quotient/remainder idx cols))
          (values (Vec2 r c) (vector-ref (vector-ref data r) c)))
        add1
        0
        (lambda (idx) (< idx total))
        #f
        #f))))

(module+ test
  (check-equal?
    (for/list ([(p ch) (in-grid (rows->grid '("ab" "cd")))])
      (cons p ch))
    (list (cons (Vec2 0 0) #\a)
          (cons (Vec2 0 1) #\b)
          (cons (Vec2 1 0) #\c)
          (cons (Vec2 1 1) #\d))))

