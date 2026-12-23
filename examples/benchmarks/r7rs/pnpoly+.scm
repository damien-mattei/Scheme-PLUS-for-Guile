;; pnpoly : is a point in a polygon ? : floats read in vectors , comparisons.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in pnpoly.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm pnpoly+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define (pt-in-poly2 xp yp x y)
  (type #(flonum?) xp yp) ; vectors of floats
  (type flonum? x y)
  (type ℕ i) ; i is only read as an index when it is >= 0
  {c <+ #f}
  {j <+ 0}
  (type ℕ j)
  (for ({i <+ (vector-length xp) - 1} {i >= 0} {i := i - 1})
    {c := (if {((yp[i] > y or y >= yp[j]) and (yp[j] > y or y >= yp[i]))
               or x >= xp[i] + (xp[j] - xp[i]) * (y - yp[i]) / (yp[j] - yp[i])}
              c
              (not c))}
    {j := i})
  c)

(define (run input1 input2)
  {count <+ 0}
  {xp <+ (list->vector (vector->list input1))}
  {yp <+ (list->vector (vector->list input2))}
  (when (pt-in-poly2 xp yp 0.5 0.5) {count := count + 1})
  (when (pt-in-poly2 xp yp 0.5 1.5) {count := count + 1})
  (when (pt-in-poly2 xp yp -0.5 1.5) {count := count + 1})
  (when (pt-in-poly2 xp yp 0.75 2.25) {count := count + 1})
  (when (pt-in-poly2 xp yp 0.0 2.01) {count := count + 1})
  (when (pt-in-poly2 xp yp -0.5 2.5) {count := count + 1})
  (when (pt-in-poly2 xp yp -1.0 -0.5) {count := count + 1})
  (when (pt-in-poly2 xp yp -1.5 0.5) {count := count + 1})
  (when (pt-in-poly2 xp yp -2.25 -1.0) {count := count + 1})
  (when (pt-in-poly2 xp yp 0.5 -0.25) {count := count + 1})
  (when (pt-in-poly2 xp yp 0.5 -1.25) {count := count + 1})
  (when (pt-in-poly2 xp yp -0.5 -2.5) {count := count + 1})
  count)

(define px '#(0.0 1.0 1.0 0.0 0.0 1.0 -0.5 -1.0 -1.0 -2.0 -2.5 -2.0 -1.5 -0.5 1.0 1.0 0.0 -0.5 -1.0 -0.5))
(define py '#(0.0 0.0 1.0 1.0 2.0 3.0 2.0 3.0 0.0 -0.5 -1.0 -1.5 -2.0 -2.0 -1.5 -1.0 -0.5 -1.0 -1.0 -0.5))

(run-benchmark "pnpoly" "Scheme+"
  (lambda () (run-times 200000 (lambda () (run (hide px) (hide py)))))
  (lambda (r) {r = 6}))
