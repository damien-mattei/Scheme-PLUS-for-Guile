;; primes : the primes less than n , a sieve on lists.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks. Written by Eric Mohr.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in primes.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm primes+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define (interval-list m n)
  (type fixnum? m n)
  (if {m > n}
      '()
      (cons m (interval-list {m + 1} n))))

(define (sieve l)
  (type (fixnum?) l) ; a list of fixnums

  (define (remove-multiples n l)
    (type fixnum? n)
    (type (fixnum?) l)
    (if (null? l)
        '()
        (if {(remainder (car l) n) = 0}
            (remove-multiples n (cdr l))
            (cons (car l) (remove-multiples n (cdr l))))))

  (if (null? l)
      '()
      (cons (car l) (sieve (remove-multiples (car l) (cdr l))))))

(define (primes<= n)
  (sieve (interval-list 2 n)))

(run-benchmark "primes" "Scheme+"
  (lambda () (length (run-times 8000 (lambda () (primes<= (hide 1000))))))
  (lambda (r) {r = 168}))
