#lang racket/base

(require "lib.rkt"
         racket/match
         syntax/parse/define)

(provide part1 part2)

(define (part1)
  (define instructions (map compile (read-strings #px"[\\s\\[\\]]")))
  (all-sum/bfs instructions #:max-depth 3))

(define (part2)
  (define instructions (map compile (read-strings #px"[\\s\\[\\]]")))
  (all-sum/bfs instructions))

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
    [(regexp #rx"^([0-9])->([0-9])$" (list _ A B)) (REPLACE (string-ref A 0) (string-ref B 0))]
    ["oct" (OCT)]
    ["bksp" (BKSP)]))

;; a fast specialized inplace version of string-replace
(define (string-replace-char! str ch1 ch2)
  (for ([ch (in-string str)]
        [i (in-naturals)])
    (when (char=? ch ch1)
      (string-set! str i ch2)))
  str)

(define (interpret inst R)
  (match inst
    [(APPEND A) (+ (* R 10) A)]
    [(MUL A) (* R A)]
    [(DIV A) (quotient R A)]
    [(REPLACE A B) (string->number (string-replace-char! (number->string R) A B))]
    [(OCT) (string->number (number->string R 8))]
    [(BKSP) (quotient R 10)]))

(define (all-sum/bfs instructions
                     #:max-depth [max-depth +inf.0])
  (define (next-states r)
    (for*/list ([inst (in-list instructions)]
                [next (in-value (interpret inst r))]
                #:when (< next LIMIT))
      next))

  (for/sum ([layer (in-bfs-layers '(0) next-states #:mark! (make-vector-marker LIMIT))]
            [depth (in-naturals)]
            #:final (= depth max-depth))
    (for/sum ([result (in-list layer)])
      result)))
