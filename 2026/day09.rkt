#lang racket/base

;; This is a CSP (Constraint Satisfaction Problem).
;; Idea:
;; Each cell stores all possible candidates tiles. When a tile at a cell is known, propagate the
;; information to neighbors recursively and reduce their candidates.
;; At the beginning, in the empty grid, each cell has all candidates.
;; Then propagate known tiles that are from the input. After complete, it's the result of part 1.
;; For the rest cells that still have multiple candidates, run backtracking search with new rule
;; from part 2, it's the result of part 2.

;; Part 1:
;; [Local rule] Each tile's connection rule
;; Use AC-3 (Arc Consistency Algorithm) constraint propagation.
;; Part 2:
;; [Global rule] Only a single loop exists, all non-obstruction tiles are in the loop.
;; Run Part 1, then MRV (Minimum Remaining Values) backtracking search with a DSU (Disjoint Set Union).
;; DSU is used to quickly identify if a loop is formed after connect two tiles, and the loop's size.
;; Backtrack search requires this DSU to be rollbackable.

(require "grid.rkt"
         racket/fixnum
         racket/list
         racket/port
         racket/string)

(provide part1 part2 pretty-board)

;; --- Entry Points ---

(define (part1)
  (solve #:search? #f))

(define (part2)
  (solve #:search? #t))

;; Display a board using pretty unicode box drawing characters, instead of weird 7, J characters.
;; Read the board from current-input-port.
(define (pretty-board)
  (list->string
    (for/list ([ch (in-string (string-trim (port->string)))])
      (if (char-whitespace? ch)
          ch
          (Tile-pretty-ch (hash-ref CHAR->TILE ch))))))

(define (solve #:search? search?)
  (define-values (solver init-cells) (make-solver (rows->grid (port->lines))))

  (for ([pos (in-list init-cells)])
    (propagate-from! solver pos))
  (when search?
    (define pending-cells
      (for/list ([(pos cands) (in-grid (Solver-cands solver))]
                 #:when (> (candidates-count cands) 1))
        pos))
    (search! solver pending-cells))
  (solver-print-time solver))

;; --- CSP Solver ---

;; `cands`: candidate tile set per cell.
;; `dsu`: DSU data structure, stores component size (number) at roots, and parent Vec2 at non-roots.
;; `history`: a list of operations, used to rollback in backtracking search.
;; `total-pipes`: total count of all non-obstruction cells in the input.
(struct Solver (cands dsu [history #:mutable] total-pipes)
  #:transparent
  #:authentic
  #:sealed)

(define (make-solver input-grid)
  (define rows (Grid-rows input-grid))
  (define cols (Grid-cols input-grid))
  (define total-pipes
    (for/sum ([(_ ch) (in-grid input-grid)]
              #:when (not (char=? ch (Tile-ch TILE-OBSTRUCTION))))
      1))
  (define solver
    (Solver (make-grid rows cols ALL-PIPE-CANDIDATES) (make-grid rows cols 1) '() total-pipes))

  (define init-cells
    (for/list ([(pos ch) (in-grid input-grid)]
               #:do [(define init-cands (initial-cell-cands input-grid pos ch))]
               #:when (not (candidates=? init-cands ALL-PIPE-CANDIDATES)))
      (set-cell! solver pos init-cands)
      pos))

  (values solver init-cells))

(define (initial-cell-cands grid pos ch)
  (define tile (hash-ref CHAR->TILE ch))
  (cond
    [(eq? tile TILE-DAMAGED)
     (for/fold ([cands ALL-PIPE-CANDIDATES])
               ([dir (in-list DIR4)]
                #:when (not (grid-in-bounds? grid (vec2+ pos dir))))
       (candidates-remove-dir cands dir))]
    [else (tile->candidates tile)]))

(define (propagate-from! solver pos)
  (define cands (Solver-cands solver))
  (define cur-cands (grid-ref cands pos))

  (for/and ([dir (in-list DIR4)]
            #:do [(define next-pos (vec2+ pos dir))]
            #:when (grid-in-bounds? cands next-pos)
            #:do [(define old-cands (grid-ref cands next-pos))
                  (define new-cands (candidates-constrain-neighbor cur-cands dir old-cands))]
            #:when (not (candidates=? new-cands old-cands)))
    (and (set-cell! solver next-pos new-cands)
         (propagate-from! solver next-pos))))

(define (search! solver pending-cells)
  (define-values (cell remaining) (pick-cell solver pending-cells))
  (cond
    [(not cell) #t]
    [else
     (define cell-cands (grid-ref (Solver-cands solver) cell))
     (for/or ([tile (in-list PIPE-TILES)]
              #:when (candidates-has? cell-cands tile))
       (try-branch! solver
                    (lambda ()
                      (and (set-cell! solver cell (tile->candidates tile))
                           (propagate-from! solver cell)
                           (search! solver remaining)))))]))

(define (pick-cell solver pending-cells)
  (define cands (Solver-cands solver))
  (define remaining
    (dropf pending-cells (lambda (pos) (candidates-fixed? (grid-ref cands pos)))))
  (define cell
    (for/fold ([min-count +inf.0] [min-cell #f] #:result min-cell)
              ([pos (in-list remaining)]
               #:do [(define count (candidates-count (grid-ref cands pos)))]
               #:when (< 1 count min-count)
               #:final (= count 2))
      (values count pos)))
  (values cell remaining))

;; Shrink cell's candidate set, enforcing the single loop rule.
;; Returns #f on contradiction (empty domain or premature closed loop), #t otherwise.
(define (set-cell! solver pos new-cands)
  (grid-set/undo! solver (Solver-cands solver) pos new-cands)
  (cond
    [(candidates-empty? new-cands) #f]
    [(candidates-fixed-pipe new-cands)
     => (lambda (tile) (connect-fixed-pipe! solver pos tile))]
    [else #t]))

(define (connect-fixed-pipe! solver pos tile)
  (define cands (Solver-cands solver))
  (define dsu (Solver-dsu solver))
  (for/and ([dir (in-list (Tile-dirs tile))]
            #:do [(define neighbor (vec2+ pos dir))]
            #:when (and (grid-in-bounds? cands neighbor)
                        (candidates-fixed-pipe (grid-ref cands neighbor))))
    (or (dsu-union! solver neighbor pos)
        (= (dsu-size dsu pos) (Solver-total-pipes solver)))))

(struct Undo (grid pos old) #:authentic #:sealed)

(define (grid-set/undo! solver grid pos val)
  (define old (grid-ref grid pos))
  (set-Solver-history! solver (cons (Undo grid pos old) (Solver-history solver)))
  (grid-set! grid pos val))

(define (try-branch! solver proc)
  (define mark (Solver-history solver))
  (or (proc)
      (begin
        (rollback! solver mark)
        #f)))

(define (rollback! solver mark)
  (let loop ([h (Solver-history solver)])
    (cond
      [(eq? h mark)
       (set-Solver-history! solver h)]
      [else
       (define u (car h))
       (grid-set! (Undo-grid u) (Undo-pos u) (Undo-old u))
       (loop (cdr h))])))

(define (solver-print-time solver)
  (for/sum ([(pos cands) (in-grid (Solver-cands solver))]
            #:do [(define tile (candidates-fixed-pipe cands))]
            #:when tile)
    (* (Tile-print-time tile)
       (+ (* (Vec2-col pos) 1000) (Vec2-row pos) 1))))

;; --- Rollback DSU ---

(define (dsu-find dsu pos)
  (define val (grid-ref dsu pos))
  (if (number? val) pos (dsu-find dsu val)))

(define (dsu-size dsu pos)
  (grid-ref dsu (dsu-find dsu pos)))

;; Union a and b; returns #t if merged, #f if already in the same component.
(define (dsu-union! solver a b)
  (define dsu (Solver-dsu solver))
  (define root-a (dsu-find dsu a))
  (define root-b (dsu-find dsu b))
  (cond
    [(equal? root-a root-b) #f]
    [else
     (define size-a (grid-ref dsu root-a))
     (define size-b (grid-ref dsu root-b))
     (define-values (child root)
       (if (< size-a size-b) (values root-a root-b) (values root-b root-a)))
     (grid-set/undo! solver dsu child root)
     (grid-set/undo! solver dsu root (+ size-a size-b))
     #t]))

;; --- Tiles ---

(struct Tile (ch pretty-ch print-time dirs) #:transparent #:authentic #:sealed)

(define PIPE-TILES
  (list (Tile #\| #\│ 2 (list DIR-UP DIR-DOWN))
        (Tile #\- #\─ 3 (list DIR-LEFT DIR-RIGHT))
        (Tile #\F #\┌ 5 (list DIR-RIGHT DIR-DOWN))
        (Tile #\7 #\┐ 7 (list DIR-LEFT DIR-DOWN))
        (Tile #\L #\└ 11 (list DIR-UP DIR-RIGHT))
        (Tile #\J #\┘ 13 (list DIR-UP DIR-LEFT))))

(define TILE-DAMAGED (Tile #\. #\· #f DIR4))
(define TILE-OBSTRUCTION (Tile #\# #\# #f '()))

(define CHAR->TILE
  (for/hash ([tile (in-list (list* TILE-DAMAGED TILE-OBSTRUCTION PIPE-TILES))])
    (values (Tile-ch tile) tile)))

;; --- Candidate Set (Bitset) ---

(define TILE->BIT
  (for/hasheq ([tile (in-list (cons TILE-OBSTRUCTION PIPE-TILES))]
               [i (in-naturals)])
    (values tile (fxlshift 1 i))))

(define BIT->PIPE
  (for/hasheq ([tile (in-list PIPE-TILES)])
    (values (hash-ref TILE->BIT tile) tile)))

(define (tile->candidates tile) (hash-ref TILE->BIT tile))

(define ALL-PIPE-CANDIDATES
  (for/sum ([tile (in-list PIPE-TILES)])
    (tile->candidates tile)))

(define DIR->MASKS
  (let ()
    (define (mask-for dir)
      (for/sum ([tile (in-list PIPE-TILES)]
                #:when (member dir (Tile-dirs tile)))
        (tile->candidates tile)))
    (for/list ([dir (in-list DIR4)])
      (list dir (mask-for dir) (mask-for (vec2-reverse dir))))))

(define (candidates-empty? cands) (fx= cands 0))
(define (candidates=? a b) (fx= a b))
(define (candidates-count cands) (fxpopcount cands))
(define (candidates-fixed? cands) (fx= (fxpopcount cands) 1))
(define (candidates-has? cands tile) (not (fx= 0 (fxand cands (tile->candidates tile)))))
(define (candidates-fixed-pipe cands) (hash-ref BIT->PIPE cands #f))

(define (candidates-remove-dir cands dir)
  (fxand cands (fxnot (cadr (assq dir DIR->MASKS)))))

(define (candidates-constrain-neighbor cur-cands dir neighbor-cands)
  (define entry (assq dir DIR->MASKS))
  (define cur-mask (cadr entry))
  (define opp-mask (caddr entry))
  (define shared (fxand cur-cands cur-mask))
  (cond
    [(fx= shared 0) (fxand neighbor-cands (fxnot opp-mask))]
    [(fx= shared cur-cands) (fxand neighbor-cands opp-mask)]
    [else neighbor-cands]))
