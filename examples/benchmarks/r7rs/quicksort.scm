;; quicksort : sorts a vector of integers with a procedure of comparison given as argument.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks. Probably from the thesis of Lars Hansen (quick-1 , figure 35 , page 132).
;; Changes : the vector is filled by another generator of random integers ; the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme ; the one in Scheme+ is in quicksort+.scm.

(use-modules (bench-common))

(define (quick-1 v less?)
  
  (define (helper left right)
    (if (< left right)
        (let ((median (partition v left right less?)))
          (if (< (- median left) (- right median))
              (begin (helper left (- median 1))
                     (helper (+ median 1) right))
              (begin (helper (+ median 1) right)
                     (helper left (- median 1)))))
        v))
  
  (helper 0 (- (vector-length v) 1)))


(define (partition v left right less?)
  (let ((mid (vector-ref v right)))
    
    (define (uploop i)
      (let ((i (+ i 1)))
        (if (and (< i right) (less? (vector-ref v i) mid))
            (uploop i)
            i)))
    
    (define (downloop j)
      (let ((j (- j 1)))
        (if (and (> j left) (less? mid (vector-ref v j)))
            (downloop j)
            j)))
    
    (define (ploop i j)
      (let* ((i (uploop i))
             (j (downloop j)))
        (let ((tmp (vector-ref v i)))
          (vector-set! v i (vector-ref v j))
          (vector-set! v j tmp)
          (if (< i j)
              (ploop i j)
              (begin (vector-set! v j (vector-ref v i))
                     (vector-set! v i (vector-ref v right))
                     (vector-set! v right tmp)
                     i)))))
    
    (ploop (- left 1) right)))

;; the vector to sort is filled by random-vector (bench-common) , before the measure
(define v0 (random-vector 10000 1000000))

(run-benchmark "quicksort" "Scheme"
  (lambda () (run-times 250 (lambda () (quick-1 (vector-copy v0) (hide (lambda (x y) (< x y)))))))
  sorted?)
