;; pnpoly : is a point in a polygon ? : floats read in vectors , comparisons.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme ; the one in Scheme+ is in pnpoly+.scm.

(use-modules (bench-common))

(define (pt-in-poly2 xp yp x y)
  (let loop ((c #f) (i (- (vector-length xp) 1)) (j 0))
    (if (< i 0)
      c
      (if (or (and (or (> (vector-ref yp i) y)
                       (>= y (vector-ref yp j)))
                   (or (> (vector-ref yp j) y)
                       (>= y (vector-ref yp i))))
              (>= x
                       (+ (vector-ref xp i)
                               (/ (*
                                        (- (vector-ref xp j)
                                                (vector-ref xp i))
                                        (- y (vector-ref yp i)))
                                       (- (vector-ref yp j)
                                               (vector-ref yp i))))))
        (loop c (- i 1) i)
        (loop (not c) (- i 1) i)))))

(define (run input1 input2)
  (let ((count 0)
        (xp (list->vector (vector->list input1)))
        (yp (list->vector (vector->list input2))))
    (when (pt-in-poly2 xp yp .5 .5) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp .5 1.5) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp -.5 1.5) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp .75 2.25) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp 0. 2.01) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp -.5 2.5) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp -1. -.5) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp -1.5 .5) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp -2.25 -1.) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp .5 -.25) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp .5 -1.25) (set! count (+ count 1)))
    (when (pt-in-poly2 xp yp -.5 -2.5) (set! count (+ count 1)))
    count))

(define px '#(0. 1. 1. 0. 0. 1. -.5 -1. -1. -2. -2.5 -2. -1.5 -.5 1. 1. 0. -.5 -1. -.5))
(define py '#(0. 0. 1. 1. 2. 3. 2. 3. 0. -.5 -1. -1.5 -2. -2. -1.5 -1. -.5 -1. -1. -.5))

(run-benchmark "pnpoly" "Scheme"
  (lambda () (run-times 200000 (lambda () (run (hide px) (hide py)))))
  (lambda (r) (= r 6)))
