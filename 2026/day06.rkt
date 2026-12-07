#lang racket/base

(require "lib.rkt"
         "grid.rkt"
         racket/port
         racket/match
         racket/list)

(provide part1 part2)

(define (part1)
  (define graph (read-graph))
  (for/last ([layer (in-bfs-layers (corners-of graph) (neighbors-of graph) (set-marker))])
    (car layer)))

(define (part2)
  (define graph (read-graph))
  (define corners (corners-of graph))

  ;; corner A is a random corner
  (define corner-a (car corners))
  (define dist-to-a (distance-from-node graph corner-a))

  ;; B is a adjacent corner of A
  (define corner-b (argmin (λ (c) (hash-ref dist-to-a c)) (cdr corners)))
  (define dist-to-b (distance-from-node graph corner-b))

  (define (pos-of node)
    (define da (hash-ref dist-to-a node))
    (define db (hash-ref dist-to-b node))
    (define side (hash-ref dist-to-b corner-a))
    ;; Let a node's position in the grid be (r, c), then
    ;; da = r + c
    ;; db = (side - r) + c
    ;; calculate r and c from da, db, side
    (Vec2 (quotient (+ side (- da db)) 2)
          (quotient (+ da db (- side)) 2)))

  (define pos-of-2026 (compute-2026 pos-of))
  (format "~a,~a" (Vec2-row pos-of-2026) (Vec2-col pos-of-2026)))

;; Brute force all 8 possible orient: 4 turns x 2 flips, find the correct orient.
(define (compute-2026 pos-of)
  (define pos-of-1 (Vec2 47 30))
  (define pos-of-2 (Vec2 29 59))
  (define pos-of-3 (Vec2 56 35))

  (define (to-real-pos node flip? turns)
    (define 1->node (vec2- (pos-of node) (pos-of 1)))
    (define real-1->node (if flip? (Vec2 (Vec2-col 1->node) (Vec2-row 1->node)) 1->node))
    (vec2+ pos-of-1 (vec2-turn real-1->node turns)))

  (for*/first ([flip? (in-list '(#t #f))]
               [turns (in-range 4)]
               #:when (and (equal? pos-of-2 (to-real-pos 2 flip? turns))
                           (equal? pos-of-3 (to-real-pos 3 flip? turns))))
    (to-real-pos 2026 flip? turns)))

(define (read-graph)
  (define graph (make-hash))

  (define (add-edge! from to)
    (hash-update! graph from (λ (old) (cons to old)) '()))

  (for ([line (in-list (port->lines))])
    (define numbers (regexp-match* #px"\\d+" line))
    (match-define (cons node neighbors) (map string->number numbers))
    (for ([ne (in-list neighbors)])
      (add-edge! node ne)
      (add-edge! ne node)))
  graph)

(define (corners-of graph)
  (for/list ([(node neighbors) (in-hash graph)]
             #:when (= 2 (length neighbors)))
    node))

(define (neighbors-of graph)
  (λ (node) (hash-ref graph node)))

(define (distance-from-node graph node)
  (for/hash ([(node depth) (in-bfs node (neighbors-of graph) (set-marker))])
    (values node depth)))


