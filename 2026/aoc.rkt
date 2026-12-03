#lang racket/base

;; AoC 2026 CLI manager: run, fetch, new, and submit solutions.

(require advent-of-code
         racket/file
         racket/format
         racket/match
         racket/port
         racket/runtime-path)

(define year 2026)

(define-runtime-path here ".")

;; --- CLI Entry ---

(define (cli)
  (match (vector->list (current-command-line-arguments))
    [(list-rest "run" args)
     (cmd-run args)]
    [(list "test")
     (cmd-test-all)]
    [(list "test" day-str)
     (cmd-test (parse-day day-str))]
    [(list "fetch" day-str)
     (cmd-fetch (parse-day day-str))]
    [(list "new" day-str)
     (cmd-new (parse-day day-str))]
    [(list "submit" day-str part-str)
     (cmd-submit (parse-day day-str) (parse-part part-str))]
    [(or (list) (list "-h") (list "--help") (list "help"))
     (eprintf "~a" usage-text)]
    [args
     (eprintf "~a" usage-text)
     (error 'aoc "Unknown command: ~a" args)]))

;; --- Commands ---

(define (cmd-run args)
  (match args
    [(list day-str)
     (run-parts (parse-day day-str) '(part1 part2) 'stdin)]
    [(list day-str (or "-i" "--input"))
     (run-parts (parse-day day-str) '(part1 part2) 'input)]
    [(list day-str (or "-f" "--file") file)
     (run-parts (parse-day day-str) '(part1 part2) (list 'file file))]
    [(list day-str part-str)
     (run-parts (parse-day day-str) (list (part->symbol part-str)) 'stdin)]
    [(list day-str part-str (or "-i" "--input"))
     (run-parts (parse-day day-str) (list (part->symbol part-str)) 'input)]
    [(list day-str part-str (or "-f" "--file") file)
     (run-parts (parse-day day-str) (list (part->symbol part-str)) (list 'file file))]
    [_
     (error 'aoc "Usage: aoc.rkt run <day> [part] [-i | -f <file>]")]))

(define (run-day-tests day)
  (define ds (day-string day))
  (define dir (day-input-dir day))
  (define cases (file->value (build-path dir "tests.rktd")))
  (for ([tc (in-list cases)])
    (match-define (list part file expected) tc)
    (define sym (part->symbol part))
    (define fn (dynamic-require (day-source-file day) sym))
    (define actual (with-input-from-string (file->string (build-path dir file)) fn))
    (unless (equal? actual expected)
      (error 'aoc "FAIL [~a ~a ~a]: got ~s, expected ~s" ds sym file actual expected)))
  (length cases))

(define (cmd-test day)
  (eprintf "~a passed\n" (run-day-tests day)))

(define (cmd-test-all)
  (define total
    (for/sum ([day (in-range 1 13)]
              #:when (file-exists? (build-path (day-input-dir day) "tests.rktd")))
      (run-day-tests day)))
  (eprintf "~a passed\n" total))

(define (cmd-fetch day)
  (make-directory* (day-input-dir day))
  (define content (fetch-aoc-input (find-session) year day #:cache #f))
  (display-to-file content (day-input-file day) #:exists 'replace))

(define (cmd-new day)
  (define dir (day-input-dir day))
  (make-directory* dir)
  (display-to-file day-template (day-source-file day) #:exists 'error)
  (display-to-file "" (build-path dir "example.txt") #:exists 'error)
  (display-to-file "()\n" (build-path dir "tests.rktd") #:exists 'error))

(define (cmd-submit day part)
  (define fn (dynamic-require (day-source-file day) (part->symbol part)))
  (define answer (with-input-from-string (file->string (day-input-file day)) fn))
  (displayln (aoc-submit (find-session) year day part answer)))

;; --- Execution & Input ---

(define (run-parts day parts source)
  (define input (read-input day source))
  (for ([sym (in-list parts)])
    (define fn (dynamic-require (day-source-file day) sym))
    (collect-garbage)
    (define t0 (current-inexact-monotonic-milliseconds))
    (define gc0 (current-gc-milliseconds))
    (define answer (with-input-from-string input fn))
    (define elapsed (- (current-inexact-monotonic-milliseconds) t0))
    (define gc (- (current-gc-milliseconds) gc0))
    (displayln answer)
    (flush-output)
    (eprintf "[~a] ~a ms (gc: ~a ms)\n"
             sym
             (~r elapsed #:precision '(= 3))
             gc)))

(define (read-input day source)
  (match source
    ['stdin (port->string)]
    ['input (file->string (day-input-file day))]
    [(list 'file path) (file->string path)]))

;; --- Parsing & Paths ---

(define (parse-int-in str lo hi label)
  (define n (string->number str))
  (unless (and (exact-integer? n) (<= lo n hi))
    (error 'aoc "Invalid ~a (expected ~a..~a): ~a" label lo hi str))
  n)

(define (parse-day str) (parse-int-in str 1 12 "day"))
(define (parse-part str) (parse-int-in str 1 2 "part"))

(define (part->symbol part)
  (match part
    [(or 1 "1") 'part1]
    [(or 2 "2") 'part2]
    [(? symbol? sym) sym]
    [str (string->symbol str)]))

(define (day-string day)
  (format "day~a" (~r day #:min-width 2 #:pad-string "0")))

(define (day-input-dir day)
  (build-path here "input" (day-string day)))

(define (day-input-file day)
  (build-path (day-input-dir day) "input.txt"))

(define (day-source-file day)
  (build-path here (format "~a.rkt" (day-string day))))

;; --- Templates ---

(define usage-text #<<EOF
Usage:
  racket aoc.rkt run <day> [part] [-i | -f <file>]
  racket aoc.rkt test [day]
  racket aoc.rkt fetch <day>
  racket aoc.rkt new <day>
  racket aoc.rkt submit <day> <part>

EOF
  )

(define day-template #<<EOF
#lang racket/base

(require "lib.rkt")

(provide part1 part2)

(define (part1)
  (error 'part1 "not implemented"))

(define (part2)
  (error 'part2 "not implemented"))

EOF
  )

(module+ main
  (cli))
