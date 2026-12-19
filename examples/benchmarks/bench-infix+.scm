
;; Scheme+ as it is usually written , without the type annotation : infix expressions , <+ and := instead of let , the
;; loops for and while , square brackets for the vectors. The same operations as the other versions , in the same order ,
;; so the results are the same. The code is the same in the six versions of Scheme+.
;;
;; The benchmarks of Scheme+ for Guile , translated from the benchmarks of Scheme+ for Racket (section "Type annotation
;; and inference" of its manual) : the same four programs written five times : in Scheme (bench-scheme.scm) ; in Scheme+
;; with the same prefix source , without and with the type annotation (bench-scheme+.scm , bench-annotated+.scm) ; in
;; Scheme+ as it is usually written , infix , <+ and := instead of let , square brackets , without and with the type
;; annotation (bench-infix+.scm , bench-infix-annotated+.scm).
;; To run them : ./run-benchmarks.sh (each program converted , compiled by the auto-compiler of Guile , and run , on a
;; machine at rest) ; bench-common.scm : build-vector and the measure (the median of 3 elapsed times).
;;
;; Author: Damien Mattei

(use-modules (Scheme+) (bench-common))

 ;; 1. floats : polynomial by Horner , sigmoid and its derivative , on n points
 (define (bench-float n)
   {x <+ 0.0}
   {acc <+ 0.0}
   (for ({i <+ 0} {i < n} {i := i + 1})
     {p <+ 1.0 + x * (2.0 + x * (3.0 + x * 4.0))}
     {s <+ 1.0 / (1.0 + (exp (- p)))}
     {acc := acc + s * (1.0 - s)}
     {x := x + 0.000001})
   acc)

 ;; 2. product of matrices : vectors of vectors of floats
 (define (make-matrix n v)
   (build-vector n (lambda (i) (build-vector n (lambda (j) {v * (1.0 + (exact->inexact (modulo {i + j} 7)))})))))

 (define (matrix-product A B n)
   (define (res i j) ; the element i j of the product : the inner loop is in its own procedure
     {Ai <+ A[i]} ; the line i of A , read once
     {sum <+ 0.0}
     (for ({k <+ 0} {k < n} {k := k + 1})
       {sum := sum + Ai[k] * B[k][j]})
     sum)
   (build-vector n (lambda (i) (build-vector n (lambda (j) (res i j))))))

 (define (bench-matrix n times)
   {A <+ (make-matrix n 0.5)}
   {B <+ (make-matrix n 0.25)}
   {trace <+ 0.0}
   (for ({t <+ 0} {t < times} {t := t + 1})
     {C <+ (matrix-product A B n)}
     {trace := trace + C[0][0]})
   trace)

 ;; 3. integers : the lengths of the flights of Syracuse (Collatz) up to n
 (define (flight k)
   {len <+ 0}
   (while {k ≠ 1}
     {k := (if {(remainder k 2) = 0} (quotient k 2) {3 * k + 1})}
     {len := len + 1})
   len)

 (define (bench-integer n)
   {total <+ 0}
   (for ({k <+ 1} {k <= n} {k := k + 1})
     {total := total + (flight k)})
   total)

 ;; 4. mixed : integration by the method of the trapezoids of x^3 - 2x + 1 on [0,10]
 (define (f x)
   {x * (x * x) - 2.0 * x + 1.0})

 (define (bench-trapezoid n)
   {h <+ 10.0 / (exact->inexact n)}
   {x <+ h}
   {acc <+ ((f 0.0) + (f 10.0)) / 2.0}
   (for ({i <+ 1} {i < n} {i := i + 1})
     {acc := acc + (f x)}
     {x := x + h})
   {acc * h})

(run-benchmarks "Scheme+ infix" bench-float bench-matrix bench-integer bench-trapezoid)
