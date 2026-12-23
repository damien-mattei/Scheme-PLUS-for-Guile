;; gauss : a system of linear equations by the Gaussian elimination : vectors of vectors of floats.
;; Author: Damien Mattei
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in gauss.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm gauss+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

;; a system of n linear equations , whose solution is 1 1 1 ... : n lines of n + 1 floats , the last one is the right side
(define (make-line n i)
  (type ℕ n i j)
  {line <+ (make-vector {n + 1} 0.0)}
  {sum <+ 0.0}
  (for ({j <+ 0} {j < n} {j := j + 1})
    {line[j] := (exact->inexact (modulo {i * j + 7 * i + 13 * j} 101)) + (if {i = j} (exact->inexact n) 0.0)}
    {sum := sum + line[j]})
  {line[n] := sum}
  line)

(define (make-system n)
  (build-vector n (lambda (i) (make-line n i))))

;; the line , from the line k , with the greatest element in the column k
(define (pivot-line A k n)
  (type #(#(flonum?)) A) ; a vector of vectors of floats
  (type ℕ k n i)
  {p <+ k}
  (type ℕ p)
  {greatest <+ (abs A[k][k])}
  (for ({i <+ k + 1} {i < n} {i := i + 1})
    {x <+ (abs A[i][k])}
    (when {x > greatest}
      {p := i}
      {greatest := x}))
  p)

;; line := line - factor * pivot , from the column k
(define (subtract-line! line pivot factor k n)
  (type #(flonum?) line pivot)
  (type flonum? factor)
  (type ℕ k n j)
  (for ({j <+ k} {j <= n} {j := j + 1})
    {line[j] := line[j] - factor * pivot[j]}))

(type ((ℕ) procedure? (#(#(flonum?)) ℕ ℕ)) pivot-line)

(define (eliminate! A n)
  (type #(#(flonum?)) A)
  (type ℕ n i k p)
  (for ({k <+ 0} {k < n} {k := k + 1})
    {p <+ (pivot-line A k n)}
    {pivot <+ A[p]}
    {A[p] := A[k]}
    {A[k] := pivot}
    (for ({i <+ k + 1} {i < n} {i := i + 1})
      {line <+ A[i]}
      (subtract-line! line pivot {line[k] / pivot[k]} k n))))

(define (back-substitution A n)
  (type #(#(flonum?)) A)
  (type ℕ n i j) ; i is only read as an index when it is >= 0
  {x <+ (make-vector n 0.0)}
  (for ({i <+ n - 1} {i >= 0} {i := i - 1})
    {line <+ A[i]}
    {sum <+ line[n]}
    (for ({j <+ i + 1} {j < n} {j := j + 1})
      {sum := sum - line[j] * x[j]})
    {x[i] := sum / line[i]})
  x)

(define (test n)
  (type ℕ n i)
  (type #(flonum?) x)
  {A <+ (make-system n)}
  (eliminate! A n)
  {x <+ (back-substitution A n)}
  {sum <+ 0.0}
  (for ({i <+ 0} {i < n} {i := i + 1})
    {sum := sum + x[i]})
  sum)

(run-benchmark "gauss" "Scheme+"
  (lambda () (run-times 40 (lambda () (test (hide 200)))))
  (lambda (r) {(abs {r - 200.0}) < 0.1}))
