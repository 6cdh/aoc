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
  (check-exn exn:fail? (lambda () (string->number/strict "abc")))
  (check-exn exn:fail? (lambda () (string->number/strict "")))
  (check-equal? (with-input-from-string "  1 -2\n\t3 " read-numbers) '(1 -2 3))
  (check-equal? (with-input-from-string "1,2,3" (lambda () (read-numbers ","))) '(1 2 3))
  (check-equal? (with-input-from-string "" read-strings) '())
  (check-equal? (with-input-from-string "a,b" (lambda () (read-list string->symbol ","))) '(a b)))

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
  (define fast
    (for/list ([(a b) (in-pairs vec)])
      (cons a b)))
  (define seq (in-pairs vec))
  (check-equal? fast '((a . b) (a . c) (a . d) (b . c) (b . d) (c . d)))
  (check-equal? (for/list ([(a b) seq])
                  (cons a b))
                fast))
