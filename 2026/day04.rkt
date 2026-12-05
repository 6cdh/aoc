#lang racket/base

(require racket/port
         racket/string)

(provide part1 part2)

(define (part1)
  (define seqs (port->lines))
  (for/sum ([seq (in-list seqs)])
    (shortest-period seq)))

(define (shortest-period seq)
  (define len (string-length seq))
  (for/first ([period (in-range 1 (add1 len))]
              #:when (valid-period? seq period))
    period))

(define (valid-period? seq period)
  (for/and ([start (in-range period)])
    (stride-compatible? seq start period)))

(define (stride-compatible? seq start period)
  (define expected #f)
  (for/and ([ch (in-string seq start #f period)])
    (cond
      [(char=? ch #\?) #t]
      [(not expected) (set! expected ch) #t]
      [else (char=? ch expected)])))

(define (part2)
  (define seq (string-replace (port->string) "\n" ""))
  (shortest-period seq))
