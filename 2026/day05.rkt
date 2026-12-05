#lang racket/base

(require "lib.rkt"
         racket/match
         racket/string
         syntax/parse/define)

(provide part1 part2)

(define-syntax-parse-rule (define-inst (name:id data:id ...))
  (struct name (data ...) #:transparent #:authentic #:sealed))

(define-inst (APPEND A))
(define-inst (MUL A))
(define-inst (DIV A))
(define-inst (REPLACE A B))
(define-inst (OCT))
(define-inst (BKSP))

(define LIMIT 10000)

(define (compile button)
  (match button
    [(regexp #rx"^[0-9]$" (list A)) (APPEND (string->number A))]
    [(regexp #rx"^\\*([0-9])$" (list _ A)) (MUL (string->number A))]
    [(regexp #rx"^/([0-9])$" (list _ A)) (DIV (string->number A))]
    [(regexp #rx"^([0-9])->([0-9])$" (list _ A B)) (REPLACE A B)]
    ["oct" (OCT)]
    ["bksp" (BKSP)]))

(define (interpret inst R)
  (match inst
    [(APPEND A) (+ (* R 10) A)]
    [(MUL A) (* R A)]
    [(DIV A) (quotient R A)]
    [(REPLACE A B) (string->number (string-replace (number->string R) A B))]
    [(OCT) (string->number (number->string R 8))]
    [(BKSP) (quotient R 10)]))

(define (all-sum/bfs instructions
                     #:max-depth [max-depth +inf.0])
  (define has? (make-vector LIMIT #f))

  (define (search depth Rs)
    (define next-Rs
      (for*/list ([C (in-list Rs)]
                  [b (in-list instructions)]
                  [C2 (in-value (interpret b C))]
                  #:when (and (< C2 LIMIT)
                              (not (vector-ref has? C2))))
        (vector-set! has? C2 #t)
        C2))

    (when (and (pair? next-Rs)
               (< depth max-depth))
      (search (add1 depth) next-Rs)))

  (vector-set! has? 0 #t)
  (search 1 '(0))
  (for/sum ([r (in-range LIMIT)]
            #:when (vector-ref has? r))
    r))

(define (part1)
  (define instructions (map compile (read-strings #px"[\\s\\[\\]]")))
  (all-sum/bfs instructions #:max-depth 3))

(define (part2)
  (define instructions (map compile (read-strings #px"[\\s\\[\\]]")))
  (all-sum/bfs instructions))
