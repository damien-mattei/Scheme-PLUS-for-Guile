;; gauss : a system of linear equations by the Gaussian elimination : vectors of vectors of floats.
;; Author: Damien Mattei
;; This is the version in Scheme ; the one in Scheme+ is in gauss+.scm.

(use-modules (bench-common))

;; a system of n linear equations , whose solution is 1 1 1 ... : n lines of n + 1 floats , the last one is the right side
(define (make-line n i)
  (let ((line (make-vector (+ n 1) 0.0)))
    (do ((j 0 (+ j 1))
         (sum 0.0 (+ sum (vector-ref line j))))
        ((= j n) (vector-set! line n sum) line)
      (vector-set! line j (+ (exact->inexact (modulo (+ (* i j) (* 7 i) (* 13 j)) 101))
                             (if (= i j) (exact->inexact n) 0.0))))))

(define (make-system n)
  (build-vector n (lambda (i) (make-line n i))))

;; the line , from the line k , with the greatest element in the column k
(define (pivot-line A k n)
  (let loop ((i (+ k 1)) (p k) (greatest (abs (vector-ref (vector-ref A k) k))))
    (if (< i n)
        (let ((x (abs (vector-ref (vector-ref A i) k))))
          (if (> x greatest)
              (loop (+ i 1) i x)
              (loop (+ i 1) p greatest)))
        p)))

;; line := line - factor * pivot , from the column k
(define (subtract-line! line pivot factor k n)
  (do ((j k (+ j 1)))
      ((> j n))
    (vector-set! line j (- (vector-ref line j) (* factor (vector-ref pivot j))))))

(define (eliminate! A n)
  (do ((k 0 (+ k 1)))
      ((= k n))
    (let ((p (pivot-line A k n))
          (line (vector-ref A k)))
      (vector-set! A k (vector-ref A p))
      (vector-set! A p line))
    (let ((pivot (vector-ref A k)))
      (do ((i (+ k 1) (+ i 1)))
          ((= i n))
        (let ((line (vector-ref A i)))
          (subtract-line! line pivot (/ (vector-ref line k) (vector-ref pivot k)) k n))))))

(define (back-substitution A n)
  (let ((x (make-vector n 0.0)))
    (do ((i (- n 1) (- i 1)))
        ((< i 0) x)
      (let ((line (vector-ref A i)))
        (do ((j (+ i 1) (+ j 1))
             (sum (vector-ref line n) (- sum (* (vector-ref line j) (vector-ref x j)))))
            ((= j n) (vector-set! x i (/ sum (vector-ref line i)))))))))

(define (test n)
  (let ((A (make-system n)))
    (eliminate! A n)
    (let ((x (back-substitution A n)))
      (do ((i 0 (+ i 1))
           (sum 0.0 (+ sum (vector-ref x i))))
          ((= i n) sum)))))

(run-benchmark "gauss" "Scheme"
  (lambda () (run-times 40 (lambda () (test (hide 200)))))
  (lambda (r) (< (abs (- r 200.0)) 0.1)))
