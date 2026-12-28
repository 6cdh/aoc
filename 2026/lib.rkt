#lang racket/base

;; Shared AoC 2026 Racket utilities

(require racket/list
         racket/match
         racket/port
         racket/set
         racket/string
         syntax/parse/define
         racket/pretty
         (for-syntax syntax/parse
                     racket/base))

(provide @D
         @A
         pretty-display
         infix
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
         define-fast-sequence
         in-pairs
         vector-marker
         set-marker
         no-marker
         in-dfs
         in-bfs
         in-bfs-layers
         list-has?)

(define (dbg-report expr-datum vals)
  (match vals
    [(list val)
     (eprintf "[@D] ~v => ~v\n" expr-datum val)]
    [_
     (eprintf "[@D] ~v => (values" expr-datum)
     (for ([v (in-list vals)])
       (eprintf " ~v" v))
     (eprintf ")\n")])
  (apply values vals))

(define-syntax-parse-rule (@D exprs:expr ...)
  (call-with-values
    (λ () (values exprs ...))
    (λ vals
      (dbg-report '(exprs ...) vals))))

(define-syntax-parse-rule (@A expr)
  (let ([val expr])
    (when (not val)
      (eprintf "[@A] ~s => failed!\n" 'expr)
      (exit 1))))

(define-syntax (infix stx)
  (syntax-parse stx
    #:datum-literals (+ - * / quotient modulo)
    [(_ a ...+ (~and op (~or + -)) b ...+)
     #'(op (infix a ...) (infix b ...))]
    [(_ a ...+ (~and op (~or * / quotient modulo)) b ...+)
     #'(op (infix a ...) (infix b ...))]
    [(_ (a ...+ (~and op (~or + - * / quotient modulo)) b ...+))
     #'(infix a ... op b ...)]
    [(_ a)
     #'a]))

(module+ test
  (require rackunit)

  (check-equal? (infix 42) 42)
  (check-equal? (infix 1 + 2 * 3) 7)
  (check-equal? (infix (1 + 2) * 3) 9)
  (check-equal? (infix 10 - 3 - 2) 5)
  (check-equal? (infix 10 - 3 + 2) 9)
  (check-equal? (infix 20 / 4 * 2) 10)
  (check-equal? (infix 7 quotient 2) 3)
  (check-equal? (infix 7 modulo 3) 1)
  (check-equal? (infix (sub1 5) * 5 quotient 2) 10)
  (check-equal? (infix (max 1 2) + 3) 5)
  (check-equal? (infix ((integer-sqrt (infix 8 * 6 - 7)) + 1) quotient 2) 3))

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

(define-syntax-parse-rule
  (define-fast-sequence/positional
    (name:id arg:id ...)
    (~optional (~seq #:let ([let-var:id let-expr:expr] ...))
               #:defaults ([(let-var 1) '()] [(let-expr 1) '()]))
    #:state ([state-var:id state-init:expr] ...)
    #:while while-expr:expr
    #:yield [yield-expr:expr ...]
    #:next next-expr:expr)
  #:with (fallback-proc arg-expr ...) (generate-temporaries #'(name arg ...))
  #:with (bind-id ...) (generate-temporaries #'(yield-expr ...))
  (begin
    (define-sequence-syntax name
      (λ () #'fallback-proc)
      (λ (clause-stx)
        (syntax-parse clause-stx
          [[((~var bind-id id) ...)
            (_ (~var arg-expr expr) ...)]
           (syntax
             [(bind-id ...)
              (:do-in
                ([(arg ... let-var ... state-var ...)
                  (let* ([arg arg-expr] ...
                         [let-var let-expr] ...
                         [state-var state-init] ...)
                    (values arg ... let-var ... state-var ...))])
                (void)
                ([_pos #f])
                while-expr
                ([(bind-id) yield-expr] ...)
                #t
                #t
                [(begin
                   (set!-values (state-var ...) next-expr)
                   #f)])])]
          [_ #f])))
    (define (fallback-proc arg ...)
      (make-do-sequence
        (λ ()
          (let* ([let-var let-expr] ...)
            (define state-var state-init) ...
            (values (λ (_) (values yield-expr ...))
                    (λ (_)
                      (set!-values (state-var ...) next-expr)
                      #f)
                    #f
                    (λ (_) while-expr)
                    #f
                    #f)))))))

(define no-kw-arg (gensym 'no-kw-arg))

(struct lazy-sequence (thunk)
  #:authentic
  #:sealed
  #:property prop:sequence (λ (s) ((lazy-sequence-thunk s))))

(define-syntax-parse-rule
  (define-fast-sequence/kw
    (name:id arg:id ... (~seq kw:keyword [kw-var:id kw-default:expr]) ...)
    pos-seq:id)
  #:with (fallback-proc arg-expr ...) (generate-temporaries #'(name arg ...))
  #:with (kw-expr ...) (generate-temporaries #'(kw-var ...))
  #:with (kw-val ...) (generate-temporaries #'(kw-var ...))
  (begin
    (define-sequence-syntax name
      (λ () #'fallback-proc)
      (λ (clause-stx)
        (syntax-parse clause-stx
          [[(bind-id:id (... ...))
            (_ (~var arg-expr expr) ...
               (~alt (~optional (~seq kw (~var kw-expr expr))
                                #:defaults ([kw-expr (syntax kw-default)])) ...)
               (... ...))]
           (syntax [(bind-id (... ...)) (pos-seq arg-expr ... kw-expr ...)])]
          [_ #f])))
    (define (fallback-proc arg ... (~@ kw [kw-val no-kw-arg]) ...)
      (lazy-sequence
        (λ ()
          (let* ([kw-var (if (eq? kw-val no-kw-arg) kw-default kw-val)] ...)
            (pos-seq arg ... kw-var ...)))))))

(define-syntax (define-fast-sequence stx)
  (syntax-parse stx
    [(_ (name:id arg:id ...) clause ...)
     #'(define-fast-sequence/positional (name arg ...) clause ...)]
    [(_ (name:id arg:id ... (~seq kw:keyword [kw-var:id kw-default:expr]) ...+) clause ...)
     #:with (pos-seq) (generate-temporaries #'(name))
     #'(begin
         (define-fast-sequence/positional (pos-seq arg ... kw-var ...) clause ...)
         (define-fast-sequence/kw (name arg ... (~@ kw [kw-var kw-default]) ...) pos-seq))]))

(define-fast-sequence (in-pairs vec)
  #:let ([n (vector-length vec)])
  #:state ([i 0] [j 1])
  #:while (< j n)
  #:yield [(vector-ref vec i) (vector-ref vec j)]
  #:next (if (< (+ j 1) n)
             (values i (+ j 1))
             (values (+ i 1) (+ i 2))))

(module+ test
  (check-equal? (for/list ([(a b) (in-pairs #(1 2 3))])
                  (cons a b))
                '((1 . 2) (1 . 3) (2 . 3))))

(define (vector-marker limit)
  (define seen (make-vector limit #f))
  (λ (x)
    (cond
      [(vector-ref seen x) #f]
      [else
       (vector-set! seen x #t)
       #t])))

(define (set-marker)
  (define seen (mutable-set))
  (λ (x)
    (cond
      [(set-member? seen x) #f]
      [else
       (set-add! seen x)
       #t])))

(define (no-marker _)
  #t)

(define-fast-sequence (in-dfs start neighbors mark!)
  #:state ([stack (if (mark! start) (list start) '())])
  #:while (pair? stack)
  #:yield [(car stack)]
  #:next (for/fold ([acc (cdr stack)])
                   ([v (neighbors (car stack))]
                    #:when (mark! v))
           (cons v acc)))

(define-fast-sequence (in-bfs start neighbors mark!)
  #:state ([depth 0]
           [layer (if (mark! start) (list start) '())]
           [next-layer-rev '()])
  #:while (pair? layer)
  #:yield [(car layer) depth]
  #:next (let ([next-layer-rev*
                (for/fold ([acc next-layer-rev])
                          ([v (neighbors (car layer))]
                           #:when (mark! v))
                  (cons v acc))])
           (if (pair? (cdr layer))
               (values depth (cdr layer) next-layer-rev*)
               (values (add1 depth) (reverse next-layer-rev*) '()))))

(define-fast-sequence (in-bfs-layers starts neighbors mark!)
  #:state ([layer
            (for/list ([s starts]
                       #:when (mark! s))
              s)])
  #:while (pair? layer)
  #:yield [layer]
  #:next (for*/list ([u (in-list layer)]
                     [v (neighbors u)]
                     #:when (mark! v))
           v))

(module+ test
  (check-equal? (for/list ([n (in-dfs 0 (λ (x) (if (< x 2) (list (add1 x)) '())) (set-marker))])
                  n)
                '(0 1 2))
  (check-equal? (for/list ([(n d) (in-bfs 0 (λ (x) (if (< x 2) (list (add1 x)) '())) (set-marker))])
                  (cons n d))
                '((0 . 0) (1 . 1) (2 . 2)))
  (check-equal? (for/list ([layer (in-bfs-layers '(0) (λ (x) (if (< x 2) (list (add1 x)) '())) (set-marker))])
                  layer)
                '((0) (1) (2))))

(define (list-has? lst target)
  (for/or ([v (in-list lst)])
    (equal? v target)))

