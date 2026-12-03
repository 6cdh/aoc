#lang racket/base

;; Shared AoC 2026 Racket utilities

(require racket/list
         racket/match
         racket/port
         racket/string
         syntax/parse/define
         (for-syntax syntax/parse))

(provide @D
         string->number/strict
         read-strings
         read-list
         read-numbers
         take-at-most
         top-k
         frequencies
         hash-top-k
         rotate-left
         rotate-right)

(define (dbg-report expr-datum vals)
  (match vals
    [(list val)
     (eprintf "[@D] ~s => ~s\n" expr-datum val)]
    [_
     (eprintf "[@D] ~s => (values" expr-datum)
     (for ([v (in-list vals)])
       (eprintf " ~s" v))
     (eprintf ")\n")])
  (apply values vals))

(define-syntax-parse-rule (@D expr:expr)
  (call-with-values
    (λ () expr)
    (λ vals
      (dbg-report 'expr vals))))

(define (string->number/strict str)
  (define num (string->number str))
  (unless (number? num)
    (error 'string->number/strict "Not a number: ~a" str))
  num)

(define (read-strings [sep #px"\\s+"])
  (string-split (port->string) sep))

(define (read-list build [sep #px"\\s+"])
  (map build (read-strings sep)))

(define (read-numbers [sep #px"\\s+"])
  (read-list string->number/strict sep))

(define (take-at-most k lst)
  (for/list ([v (in-list lst)]
             [_ (in-range k)])
    v))

(define (top-k k lst [>? >] #:key [key values] #:cache-keys? [cache-keys? #f])
  (take-at-most k (sort lst >? #:key key #:cache-keys? cache-keys?)))

(define (frequencies seq)
  (define dict (make-hash))
  (for ([v seq])
    (hash-update! dict v add1 0))
  dict)

;; Return the top k keys of a `key -> score` hash ordered by value.
(define (hash-top-k k h [>? >])
  (map car (top-k k (hash->list h) >? #:key cdr)))

(define (rotate-left k lst)
  (cond
    [(null? lst) '()]
    [else
     (define-values (head tail)
       (split-at lst (modulo k (length lst))))
     (append tail head)]))

(define (rotate-right k lst)
  (rotate-left (- k) lst))
