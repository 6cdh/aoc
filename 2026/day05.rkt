#lang racket/base

(require "lib.rkt"
         racket/match
         racket/string
         syntax/parse/define)

(provide part1 part2)

(define-syntax-parse-rule (Inst (name:id data:id ...))
  (struct name (data ...) #:transparent #:authentic #:sealed))

(Inst (APPEND A))
(Inst (MUL A))
(Inst (DIV A))
(Inst (REPLACE A B))
(Inst (OCT))
(Inst (BKSP))

(define (compile button)
  (match button
    [(regexp #rx"^[0-9]$" (list A)) (APPEND (string->number A))]
    [(regexp #rx"^\\*([0-9])$" (list _ A)) (MUL (string->number A))]
    [(regexp #rx"^/([0-9])$" (list _ A)) (DIV (string->number A))]
    [(regexp #rx"^([0-9])->([0-9])$" (list _ A B)) (REPLACE A B)]
    ["oct" (OCT)]
    ["bksp" (BKSP)]))

(define (interpret inst C)
  (match inst
    [(APPEND A) (+ (* C 10) A)]
    [(MUL A) (* C A)]
    [(DIV A) (quotient C A)]
    [(REPLACE A B) (string->number (string-replace (number->string C) A B))]
    [(OCT) (string->number (number->string C 8))]
    [(BKSP) (quotient C 10)]))

(define (search-results buttons
                        #:max-depth [max-depth #f])
  (define limit 10000)
  (define all (make-vector limit #f))

  (define (search C depth)
    (for* ([b (in-list buttons)]
           [C2 (in-value (interpret b C))]
           #:when (and (< C2 limit)
                       (or max-depth (not (vector-ref all C2)))))
      (vector-set! all C2 #t)
      (when (or (not max-depth) (< depth max-depth))
        (search C2 (add1 depth)))))

  (search 0 1)
  (for/sum ([r (in-range limit)]
            #:when (vector-ref all r))
    r))

(define (part1)
  (define instructions (map compile (read-strings #px"[\\s\\[\\]]")))
  (search-results instructions #:max-depth 3))

(define (part2)
  (define instructions (map compile (read-strings #px"[\\s\\[\\]]")))
  (search-results instructions))
