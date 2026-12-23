;; fft : the fast Fourier transform : floats in vectors , sines and cosines.
;; Author: Damien Mattei
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in fft.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm fft+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

;; the discrete Fourier transform in place of the complex numbers re[i] + i im[i] , their number is a power of 2
(define (fft! re im)
  (type #(flonum?) re im) ; vectors of floats
  (type ℕ i k n len)
  {n <+ (vector-length re)}

  ;; the elements in the order of their index with its bits reversed : j is the reversed index of i
  {j <+ 0}
  (type ℕ j)
  (for ({i <+ 1} {i < n} {i := i + 1})
    {bit <+ (quotient n 2)}
    (type ℕ bit)
    (while {j >= bit}
      {j := j - bit}
      {bit := (quotient bit 2)})
    {j := j + bit}
    (when {i < j}
      {r <+ re[i]}
      {m <+ im[i]}
      {re[i] := re[j]}
      {im[i] := im[j]}
      {re[j] := r}
      {im[j] := m}))

  ;; the transforms of len elements from those of len / 2 elements
  (for ({len <+ 2} {len <= n} {len := 2 * len})
    {half <+ (quotient len 2)}
    (type ℕ half)
    {angle <+ -6.283185307179586 / (exact->inexact len)}
    (for ({k <+ 0} {k < half} {k := k + 1})
      {wr <+ (cos {angle * (exact->inexact k)})}
      {wi <+ (sin {angle * (exact->inexact k)})}
      (for ({i <+ k} {i < n} {i := i + len})
        {j <+ i + half}
        {xr <+ re[j]}
        {xi <+ im[j]}
        {tr <+ wr * xr - wi * xi}
        {ti <+ wr * xi + wi * xr}
        {ur <+ re[i]}
        {ui <+ im[i]}
        {re[i] := ur + tr}
        {im[i] := ui + ti}
        {re[j] := ur - tr}
        {im[j] := ui - ti}))))

;; 3 periods of a cosine on n points : the element 3 of its transform is n / 2
(define (signal n)
  (type ℕ n)
  (build-vector n (lambda (t) (cos {18.84955592153876 * (exact->inexact t) / (exact->inexact n)}))))

(define (test s)
  (type #(flonum?) s)
  {re <+ (vector-copy s)}
  {im <+ (make-vector (vector-length s) 0.0)}
  (fft! re im)
  {re[3]})

(define s0 (signal 4096))

(run-benchmark "fft" "Scheme+"
  (lambda () (run-times 400 (lambda () (test (hide s0)))))
  (lambda (r) {(abs {r - 2048.0}) < 0.1}))
