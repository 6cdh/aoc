#lang racket/base

(require rackunit
         racket/port
         "../lib.rkt")

(test-case "@D single and multi-value passthrough"
  (define err1 (open-output-string))
  (check-equal? (parameterize ([current-error-port err1]) (@D (+ 1 2))) 3)
  (check-equal? (get-output-string err1) "[@D] (+ 1 2) => 3\n")

  (define err2 (open-output-string))
  (define-values (q r)
    (parameterize ([current-error-port err2]) (@D (quotient/remainder 7 3))))
  (check-equal? (list q r) '(2 1))
  (check-equal? (get-output-string err2) "[@D] (quotient/remainder 7 3) => (values 2 1)\n"))

(test-case "readers and strict number parsing"
  (check-exn exn:fail? (λ () (string->number/strict "abc")))
  (check-exn exn:fail? (λ () (string->number/strict "")))
  (check-equal? (with-input-from-string "  1 -2\n\t3 " read-numbers) '(1 -2 3))
  (check-equal? (with-input-from-string "1,2,3" (λ () (read-numbers ","))) '(1 2 3))
  (check-equal? (with-input-from-string "" read-strings) '())
  (check-equal? (with-input-from-string "a,b" (λ () (read-list string->symbol ","))) '(a b)))

(test-case "collection helpers and rotation laws"
  (check-equal? (take-at-most 0 '(1 2)) '())
  (check-equal? (take-at-most 5 '(1 2)) '(1 2))
  (check-equal? (top-k 0 '(3 1 2)) '())
  (check-equal? (top-k 2 '((a . 1) (b . 5) (c . 3)) < #:key cdr) '((a . 1) (c . 3)))

  (check-equal? (frequencies '()) (make-hash))
  (check-equal? (hash-top-k 0 #hash((a . 1))) '())
  (check-equal? (hash-top-k 2 #hash((a . 1) (b . 5) (c . 3)) <) '(a c))

  (check-equal? (rotate-left 3 '()) '())
  (check-equal? (rotate-left 6 '(a b c d)) '(c d a b))
  (check-equal? (rotate-left -1 '(a b c d)) '(d a b c))
  (check-equal? (rotate-right 5 (rotate-left 5 '(a b c d))) '(a b c d)))

(test-case "in-pairs boundaries and runtime fallback"
  (for ([vec (in-list (list #() #(1)))])
    (check-equal? (for/list ([(a b) (in-pairs vec)])
                    (cons a b))
                  '())
    (define seq (in-pairs vec))
    (check-equal? (for/list ([(a b) seq])
                    (cons a b))
                  '()))

  (define vec #(a b c d))
  (define expected '((a . b) (a . c) (a . d) (b . c) (b . d) (c . d)))
  (check-equal? (for/list ([(a b) (in-pairs vec)])
                  (cons a b))
                expected)
  (define seq (in-pairs vec))
  (check-equal? (for/list ([(a b) seq])
                  (cons a b))
                expected))

(test-case "define-fast-sequence multi-keyword order and stateful defaults"
  (define-fast-sequence (in-stepped limit #:step [step 1] #:count [counter (box 0)])
    #:state ([i 0])
    #:while (< i limit)
    #:yield [i (unbox counter)]
    #:next (begin
             (set-box! counter (add1 (unbox counter)))
             (+ i step)))

  (check-equal? (for/list ([(i _) (in-stepped 5)])
                  i)
                '(0 1 2 3 4))
  (check-equal? (for/list ([(i _) (in-stepped 5 #:step 2)])
                  i)
                '(0 2 4))

  ;; Out-of-order keywords on both fast path and runtime fallback.
  (define c1 (box 0))
  (check-equal? (for/list ([(i _) (in-stepped 5 #:count c1 #:step 2)])
                  i)
                '(0 2 4))
  (check-equal? (unbox c1) 3)

  (define c2 (box 0))
  (define seq-explicit (in-stepped 5 #:count c2 #:step 2))
  (check-equal? (for/list ([(i _) seq-explicit])
                  i)
                '(0 2 4))
  (check-equal? (unbox c2) 3)

  ;; Omitted stateful default allocates fresh state on every iteration of a saved sequence.
  (define seq (in-stepped 5 #:step 2))
  (define expected '((0 . 0) (2 . 1) (4 . 2)))
  (check-equal? (for/list ([(i n) seq])
                  (cons i n))
                expected)
  (check-equal? (for/list ([(i n) seq])
                  (cons i n))
                expected))

(test-case "in-dfs traversal, cycles, runtime fallback, and no-marker"
  (define (graph-neighbors u)
    (case u
      [(a) '(b c)]
      [(b) '(a d)]
      [(c) '(d e)]
      [(d) '(b c)]
      [(e) '(a)]
      [else '()]))

  ;; Cyclic graph terminates and visits each reachable node once.
  (define expected '(a c e d b))
  (check-equal? (for/list ([u (in-dfs 'a graph-neighbors (set-marker))])
                  u)
                expected)

  ;; Runtime fallback matches fast path.
  (define seq (in-dfs 'a graph-neighbors (set-marker)))
  (check-equal? (for/list ([u seq])
                  u)
                expected)

  ;; no-marker disables deduplication (e.g. for tree/DAG path enumeration).
  (define (dag-neighbors u)
    (case u
      [(a) '(b c)]
      [(b c) '(d)]
      [else '()]))
  (check-equal? (for/list ([u (in-dfs 'a dag-neighbors no-marker)])
                  u)
                '(a c d b d)))

(test-case "in-bfs traversal, cycles, early stop, and custom mark!"
  (define (graph-neighbors u)
    (case u
      [(a) '(b c)]
      [(b) '(a d)]
      [(c) '(d e)]
      [(d) '(b c)]
      [(e) '(a)]
      [else '()]))

  ;; Cyclic graph terminates and visits each node once at its shortest depth.
  (define expected '((a . 0) (b . 1) (c . 1) (d . 2) (e . 2)))
  (check-equal? (for/list ([(u d) (in-bfs 'a graph-neighbors (set-marker))])
                  (cons u d))
                expected)

  ;; Runtime fallback matches fast path.
  (define seq (in-bfs 'a graph-neighbors (set-marker)))
  (check-equal? (for/list ([(u d) seq])
                  (cons u d))
                expected)

  ;; Isolated start node.
  (check-equal? (for/list ([(u d) (in-bfs 'solo (λ (_) '()) (set-marker))])
                  (cons u d))
                '((solo . 0)))

  ;; Early stop via #:break and shortest-path lookup via for/first.
  (check-equal? (for/list ([(u d) (in-bfs 'a graph-neighbors (set-marker))]
                           #:break (> d 1))
                  (cons u d))
                '((a . 0) (b . 1) (c . 1)))
  (check-equal? (for/first ([(u d) (in-bfs 'a graph-neighbors (set-marker))]
                            #:when (eq? u 'e))
                  d)
                2)

  ;; Custom mark! policy bounding integers and rejecting start.
  (define (bounded-marker limit)
    (define mark! (vector-marker limit))
    (λ (x)
      (and (<= 0 x) (< x limit) (mark! x))))

  (check-equal? (for/list ([(n d) (in-bfs 1
                                          (λ (x) (list (+ x 1) (* x 2)))
                                          (bounded-marker 5))])
                  (cons n d))
                '((1 . 0) (2 . 1) (3 . 2) (4 . 2)))
  (check-equal? (for/list ([(n d) (in-bfs 5
                                          (λ (x) (list (+ x 1)))
                                          (bounded-marker 5))])
                  (cons n d))
                '()))

(test-case "in-bfs-layers multi-source, cycles, #:final, and runtime fallback"
  (define (graph-neighbors u)
    (case u
      [(a) '(b c)]
      [(b) '(a d)]
      [(c) '(d e)]
      [(d) '(b c f)]
      [(e) '(a f)]
      [(f) '(d e)]
      [else '()]))

  ;; Single-start and multi-source (including duplicate starts deduplicated at depth 0).
  (check-equal? (for/list ([layer (in-bfs-layers '(a) graph-neighbors (set-marker))])
                  layer)
                '((a) (b c) (d e) (f)))
  (define multi-expected '((a f) (b c d e)))
  (check-equal? (for/list ([layer (in-bfs-layers '(a f a) graph-neighbors (set-marker))])
                  layer)
                multi-expected)

  ;; Empty starts produces no layers.
  (check-equal? (for/list ([layer (in-bfs-layers '() graph-neighbors (set-marker))])
                  layer)
                '())

  ;; Pairing with (in-naturals) and #:final avoids expanding past target depth.
  (define expanded '())
  (define (tracking-neighbors u)
    (set! expanded (cons u expanded))
    (graph-neighbors u))
  (check-equal? (for/list ([layer (in-bfs-layers '(a) tracking-neighbors (set-marker))]
                           [depth (in-naturals)]
                           #:final (= depth 1))
                  (cons depth layer))
                '((0 a) (1 b c)))
  ;; Only depth-0 node 'a should have been expanded to produce layer 1.
  (check-equal? expanded '(a))

  ;; Custom mark! policy.
  (define (even-marker limit)
    (define mark! (vector-marker limit))
    (λ (x)
      (and (<= 0 x) (< x limit) (even? x) (mark! x))))
  (check-equal? (for/list ([layer (in-bfs-layers '(0 1)
                                                 (λ (x) (list (+ x 1) (+ x 2)))
                                                 (even-marker 10))])
                  layer)
                '((0) (2) (4) (6) (8)))

  ;; Runtime fallback matches fast path.
  (define seq (in-bfs-layers '(a f a) graph-neighbors (set-marker)))
  (check-equal? (for/list ([layer seq])
                  layer)
                multi-expected))
