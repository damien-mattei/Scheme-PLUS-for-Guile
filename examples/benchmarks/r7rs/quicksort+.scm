;; quicksort : sorts a vector of integers with a procedure of comparison given as argument.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks. Probably from the thesis of Lars Hansen (quick-1 , figure 35 , page 132).
;; Changes : the vector is filled by another generator of random integers ; the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in quicksort.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm quicksort+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define (quick-1 v less?)

  (define (helper left right)
    (type fixnum? left right)
    (if {left < right}
        then
          {median <+ (partition v left right less?)}
          (type fixnum? median)
          (if {median - left < right - median}
              then
                (helper left {median - 1})
                (helper {median + 1} right)
              else
                (helper {median + 1} right)
                (helper left {median - 1}))
        else
          v))

  (helper 0 {(vector-length v) - 1}))

(define (partition v left right less?)
  (type #(fixnum?) v) ; a vector of fixnums
  (type ℕ left right)
  {mid <+ v[right]}
  {i <+ left - 1}
  {j <+ right}
  {tmp <+ 0}
  (type ℕ i j) ; i is only read as an index when it is >= left
  (do
    {i := i + 1}
    (while {i < right and (less? v[i] mid)}
      {i := i + 1})
    {j := j - 1}
    (while {j > left and (less? mid v[j])}
      {j := j - 1})
    {tmp := v[i]}
    {v[i] := v[j]}
    {v[j] := tmp}
   while {i < j})
  {v[j] := v[i]}
  {v[i] := v[right]}
  {v[right] := tmp}
  i)

;; the vector to sort is filled by random-vector (bench-common) , before the measure
(define v0 (random-vector 10000 1000000))

(run-benchmark "quicksort" "Scheme+"
  (lambda () (run-times 250 (lambda () (quick-1 (vector-copy v0) (hide (lambda (x y) (type fixnum? x y) {x < y}))))))
  sorted?)
