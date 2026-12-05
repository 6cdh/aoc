#lang racket/base

;; Shared AoC 2026 Racket utilities

(require racket/list
         racket/match
         racket/port
         racket/string
         syntax/parse/define
         (for-syntax syntax/parse
                     racket/base))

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
         rotate-right
         in-pairs)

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
  (string-split (port->string) sep #:repeat? #t))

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

(module+ test
  (require rackunit)

  (check-equal? (take-at-most 2 '(10 20 30)) '(10 20))
  (check-equal? (top-k 2 '(3 1 4 2)) '(4 3)))

(define (frequencies seq)
  (define dict (make-hash))
  (for ([v seq])
    (hash-update! dict v add1 0))
  dict)

;; Return the top k keys of a `key -> score` hash ordered by value.
(define (hash-top-k k h [>? >])
  (map car (top-k k (hash->list h) >? #:key cdr)))

(module+ test
  (check-equal? (frequencies '(a b a)) (make-hash '((a . 2) (b . 1))))
  (check-equal? (hash-top-k 2 #hash((a . 1) (b . 5) (c . 3))) '(b c)))

(define (rotate-left k lst)
  (cond
    [(null? lst) '()]
    [else
     (define-values (head tail)
       (split-at lst (modulo k (length lst))))
     (append tail head)]))

(define (rotate-right k lst)
  (rotate-left (- k) lst))

(module+ test
  (check-equal? (rotate-left 2 '(a b c d)) '(c d a b))
  (check-equal? (rotate-right 1 '(a b c d)) '(d a b c)))

(define-sequence-syntax in-pairs
  (lambda () #'in-pairs/proc)
  (lambda (stx)
    (syntax-parse stx
      [[(a:id b:id) (_ vec-expr:expr)]
       #'[(a b)
          (:do-in
            ([(v n) (let ([v vec-expr])
                      (values v (vector-length v)))])
            (void)
            ([i 0] [j 1])
            (< j n)
            ([(a) (vector-ref v i)]
             [(b) (vector-ref v j)])
            #t
            #t
            [(if (< (+ j 1) n) i (+ i 1))
             (if (< (+ j 1) n) (+ j 1) (+ i 2))])]])))

(define (in-pairs/proc vec)
  (define n (vector-length vec))
  (make-do-sequence
    (lambda ()
      (values
        (lambda (pos)
          (values (vector-ref vec (car pos)) (vector-ref vec (cdr pos))))
        (lambda (pos)
          (define i (car pos))
          (define j (add1 (cdr pos)))
          (cond
            [(< j n) (cons i j)]
            [(< (+ i 2) n) (cons (add1 i) (+ i 2))]
            [else #f]))
        (if (< n 2) #f (cons 0 1))
        (lambda (pos) pos)
        #f
        #f))))

(module+ test
  (check-equal? (for/list ([(a b) (in-pairs #(1 2 3))])
                  (cons a b))
                '((1 . 2) (1 . 3) (2 . 3))))

