
;; Scheme+ with the type annotation (ANNOTATION-ON) : with the forms (type ...) the reader specializes the operators ,
;; {x * y} of two flonums is read as (fl* x y) , {i + 1} of a fixnum as (fx+ i 1) ... To see the code produced :
;; guile -L <path of Scheme+ for Guile> -e main -s <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm bench-annotated+.scm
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
 ANNOTATION-ON
 ;; 1. floats : polynomial by Horner , sigmoid and its derivative , on n points

 (define (bench-float n)
   (type fixnum? n)
   (let ((acc 0.0))
     (do ((i 0 (+ i 1))
          (x 0.0 (+ x 0.000001)))
         ((>= i n) acc)
       (type fixnum? i)
       (type flonum? x)
       (let ((p (+ 1.0 (* x (+ 2.0 (* x (+ 3.0 (* x 4.0))))))))
         (type flonum? p)
         (let ((s (/ 1.0 (+ 1.0 (exp (- p))))))
           (type flonum? s)
           (set! acc (+ acc (* s (- 1.0 s)))))))))
 ;; 2. product of matrices : vectors of vectors of floats
 (define (make-matrix n v)
   (build-vector n (lambda (i) (build-vector n (lambda (j) (* v (+ 1.0 (exact->inexact (modulo (+ i j) 7)))))))))
 (define (matrix-product A B n)
   (type #(#(flonum?)) A B) ; vectors of vectors of floats
   (type fixnum? n)
   (define (res i j) ; the element i j of the product : the inner loop is in its own procedure
     (type fixnum? i j)
     (let ((Ai (vector-ref A i))) ; the line i of A , read once
       (do ((k 0 (+ k 1))
            (sum 0.0 (+ sum (* (vector-ref Ai k) (vector-ref (vector-ref B k) j)))))
           ((>= k n) sum)
         (type fixnum? k)
         (type flonum? sum))))
   (build-vector n (lambda (i) (build-vector n (lambda (j) (res i j))))))

 (define (bench-matrix n times)
   (type fixnum? n times)
   (let ((A (make-matrix n 0.5)) (B (make-matrix n 0.25)))
     (do ((t 0 (+ t 1))
          (trace 0.0 (let ((C (matrix-product A B n)))
                     (let ((c (vector-ref (vector-ref C 0) 0)))
                       (type flonum? c)
                       (+ trace c)))))
         ((>= t times) trace)
       (type fixnum? t)
       (type flonum? trace))))
 ;; 3. integers : the lengths of the flights of Syracuse (Collatz) up to n
 (define (flight k)
   (type fixnum? k)
   (do ((k k (if (= (remainder k 2) 0) (quotient k 2) (+ (* 3 k) 1)))
        (len 0 (+ len 1)))
       ((= k 1) len)
     (type fixnum? k len)))

 (define (bench-integer n)
   (type fixnum? n)
   (do ((k 1 (+ k 1))
        (total 0 (let ((l (flight k)))
                      (type fixnum? l)
                      (+ total l))))
       ((> k n) total)
     (type fixnum? k total)))
 ;; 4. mixed : integration by the method of the trapezoids of x^3 - 2x + 1 on [0,10]
 (define (f x)
   (type flonum? x)
   (+ (- (* x (* x x)) (* 2.0 x)) 1.0))
 (type ((flonum?) procedure? (flonum?)) f) ; the signature of f : (f x) is a flonum
 (define (bench-trapezoid n)
   (type fixnum? n)
   (let ((h (/ 10.0 (exact->inexact n))))
     (type flonum? h)
     (let ((acc0 (/ (+ (f 0.0) (f 10.0)) 2.0)))
       (type flonum? acc0)
       (do ((i 1 (+ i 1))
            (x h (+ x h))
            (acc acc0 (+ acc (f x))))
           ((>= i n) (* acc h))
         (type fixnum? i)
         (type flonum? x acc)))))

(run-benchmarks "Scheme+ prefix annotated" bench-float bench-matrix bench-integer bench-trapezoid)
