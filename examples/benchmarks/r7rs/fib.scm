;; fib : computes fib(n) by two recursive calls : calls of procedures , small integers.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme ; the one in Scheme+ is in fib+.scm.

(use-modules (bench-common))

(define (fib n)
  (if (< n 2)
      n
      (+ (fib (- n 1))
         (fib (- n 2)))))

(run-benchmark "fib" "Scheme"
  (lambda () (fib (hide 40)))
  (lambda (r) (= r 102334155)))
