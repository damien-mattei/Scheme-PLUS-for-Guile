;; mbrot : the Mandelbrot set : floats in a loop.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in mbrot.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm mbrot+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define (count r i step x y)
  (type flonum? r i step)
  (type fixnum? x y)
  {max-count <+ 64}
  {radius2 <+ 16.0} ; the square of the radius
  {cr <+ r + (exact->inexact x) * step}
  {ci <+ i + (exact->inexact y) * step}
  {zr <+ cr}
  {zi <+ ci}
  {zr2 <+ zr * zr}
  {zi2 <+ zi * zi}
  {c <+ 0}
  (while {c ≠ max-count and zr2 + zi2 <= radius2}
    {zi := 2.0 * (zr * zi) + ci}
    {zr := zr2 - zi2 + cr}
    {zr2 := zr * zr}
    {zi2 := zi * zi}
    {c := c + 1})
  c)

(define (mbrot matrix r i step n)
  (type #(#(fixnum?)) matrix)
  (type ℕ n x y)
  (for ({y <+ n - 1} {y >= 0} {y := y - 1})
    (for ({x <+ n - 1} {x >= 0} {x := x - 1})
      {matrix[x][y] := (count r i step x y)})))

(define (test n)
  (type ℕ n)
  {matrix <+ (build-vector n (lambda (i) (make-vector n 0)))}
  (mbrot matrix -1.0 -0.5 0.005 n)
  {matrix[0][0]})

(run-benchmark "mbrot" "Scheme+"
  (lambda () (run-times 150 (lambda () (test (hide 75)))))
  (lambda (r) {r = 5}))
