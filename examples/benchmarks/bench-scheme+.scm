
;; Scheme+ without the type annotation : the same source as bench-annotated+.scm without ANNOTATION-ON and without
;; the lines (type ...) , the generic operators of Scheme+ stay.
;;
;; The benchmarks of Scheme+ for Guile , translated from the benchmarks of Scheme+ for Racket (section "Type annotation
;; and inference" of its manual) : the same four programs written five times : in Scheme (bench-scheme.scm) ; in Scheme+
;; with the same prefix source , without and with the type annotation (bench-scheme+.scm , bench-annotated+.scm) ; in
;; Scheme+ as it is usually written , infix , <+ and := instead of let , square brackets , without and with the type
;; annotation (bench-infix+.scm , bench-infix-annotated+.scm). The definitions are written <+ (in Racket :=).
;; To run them : ./run-benchmarks.sh (each program converted , compiled by the auto-compiler of Guile , and run , on a
;; machine at rest) ; bench-common.scm : build-vector and the measure (the median of 3 elapsed times).
;;
;; Author: Damien Mattei

(use-modules (Scheme+) (bench-common))
 ;; 1. floats : polynomial by Horner , sigmoid and its derivative , on n points

 (define (bench-float n)
   (let ((acc 0.0))
     (do ((i 0 (+ i 1))
          (x 0.0 (+ x 0.000001)))
         ((>= i n) acc)
       (let ((p (+ 1.0 (* x (+ 2.0 (* x (+ 3.0 (* x 4.0))))))))
         (let ((s (/ 1.0 (+ 1.0 (exp (- p))))))
           (set! acc (+ acc (* s (- 1.0 s)))))))))
 ;; 2. product of matrices : vectors of vectors of floats
 (define (make-matrix n v)
   (build-vector n (lambda (i) (build-vector n (lambda (j) (* v (+ 1.0 (exact->inexact (modulo (+ i j) 7)))))))))
 (define (matrix-product A B n)
   (define (res i j) ; the element i j of the product : the inner loop is in its own procedure
     (let ((Ai (vector-ref A i))) ; the line i of A , read once
       (do ((k 0 (+ k 1))
            (sum 0.0 (+ sum (* (vector-ref Ai k) (vector-ref (vector-ref B k) j)))))
           ((>= k n) sum))))
   (build-vector n (lambda (i) (build-vector n (lambda (j) (res i j))))))

 (define (bench-matrix n times)
   (let ((A (make-matrix n 0.5)) (B (make-matrix n 0.25)))
     (do ((t 0 (+ t 1))
          (trace 0.0 (let ((C (matrix-product A B n)))
                     (let ((c (vector-ref (vector-ref C 0) 0)))
                       (+ trace c)))))
         ((>= t times) trace))))
 ;; 3. integers : the lengths of the flights of Syracuse (Collatz) up to n
 (define (flight k)
   (do ((k k (if (= (remainder k 2) 0) (quotient k 2) (+ (* 3 k) 1)))
        (len 0 (+ len 1)))
       ((= k 1) len)))

 (define (bench-integer n)
   (do ((k 1 (+ k 1))
        (total 0 (let ((l (flight k)))
                      (+ total l))))
       ((> k n) total)))
 ;; 4. mixed : integration by the method of the trapezoids of x^3 - 2x + 1 on [0,10]
 (define (f x)
   (+ (- (* x (* x x)) (* 2.0 x)) 1.0))
 (define (bench-trapezoid n)
   (let ((h (/ 10.0 (exact->inexact n))))
     (let ((acc0 (/ (+ (f 0.0) (f 10.0)) 2.0)))
       (do ((i 1 (+ i 1))
            (x h (+ x h))
            (acc acc0 (+ acc (f x))))
           ((>= i n) (* acc h))))))

(run-benchmarks "Scheme+ prefix" bench-float bench-matrix bench-integer bench-trapezoid)
