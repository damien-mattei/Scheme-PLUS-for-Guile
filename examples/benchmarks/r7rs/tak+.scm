;; tak : the TAKeuchi function : calls of procedures with three arguments.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in tak.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm tak+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define (tak x y z)
  (type fixnum? x y z)
  (if {y >= x}
      z
      (tak (tak {x - 1} y z)
           (tak {y - 1} z x)
           (tak {z - 1} x y))))

(run-benchmark "tak" "Scheme+"
  (lambda () (run-times 10 (lambda () (tak (hide 32) (hide 16) (hide 8)))))
  (lambda (r) {r = 9}))
