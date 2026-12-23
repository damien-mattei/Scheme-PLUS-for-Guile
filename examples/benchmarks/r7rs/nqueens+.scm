;; nqueens : the number of solutions of the problem of the n queens : lists and small integers.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in nqueens.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm nqueens+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define trace? #f)

(define (nqueens n)

  (define (iota1 n)
    (type fixnum? n)
    {l <+ '()}
    (for ({i <+ n} {i > 0} {i := i - 1})
      {l := (cons i l)})
    l)

  (type ((fixnum?) procedure? (list? list? list?)) my-try)

  (define (my-try x y z)
    (type (fixnum?) x y z) ; lists of fixnums
    (if (null? x)
        (if (null? y)
            then
              (when trace? (write z) (newline))
              1
            else
              0)
        {(if (ok? (car x) 1 z)
             (my-try (append (cdr x) y) '() (cons (car x) z))
             0)
         + (my-try (cdr x) (cons (car x) y) z)}))

  (define (ok? row dist placed)
    (type fixnum? row dist)
    (type (fixnum?) placed)
    {(null? placed) or ((car placed) ≠ row + dist
                        and (car placed) ≠ row - dist
                        and (ok? row {dist + 1} (cdr placed)))})

  (my-try (iota1 n) '() '()))

(run-benchmark "nqueens" "Scheme+"
  (lambda () (run-times 2 (lambda () (nqueens (hide 13)))))
  (lambda (r) {r = 73712}))
