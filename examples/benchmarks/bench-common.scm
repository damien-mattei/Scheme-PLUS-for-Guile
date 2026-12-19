;; bench-common.scm : what the benchmarks of Scheme+ for Guile share (translated from run-benchmarks.rkt of Scheme+ for
;; Racket) : build-vector of Racket , and the measure : the median of 3 elapsed times in ms , after a warm-up , printed
;; with the result.
;; Author: Damien Mattei

(define-module (bench-common)
  #:export (build-vector run-benchmarks))

(define (clock) (/ (* 1000. (get-internal-real-time)) internal-time-units-per-second)) ; ms

(define (build-vector n f)
  (let ((v (make-vector n 0)))
    (do ((i 0 (+ i 1))) ((= i n) v)
      (vector-set! v i (f i)))))

(define (insert x l) ; in a sorted list
  (if (or (null? l) (<= x (car l))) (cons x l) (cons (car l) (insert x (cdr l)))))

;; the times of k runs , in a sorted list , and the result of the last run
(define (runs k thunk times r)
  (if (= k 0)
      (cons times r)
      (let* ((t0 (clock)) (r (thunk)) (t1 (clock)))
        (runs (- k 1) thunk (insert (- t1 t0) times) r))))

(define (measure thunk) ; the median of 3 elapsed times in ms , after a warm-up , and the result
  (thunk)
  (let ((tr (runs 3 thunk '() #f)))
    (cons (cadr (car tr)) (cdr tr))))

(define bench (or (getenv "BENCH") "all")) ; the benchmark to run : floats , matrices , integers , trapezoids or all

;; the four benchmarks with the arguments of run-benchmarks.rkt , one line each : version ; benchmark ; time ; result
(define (run-benchmarks version bench-float bench-matrix bench-integer bench-trapezoid)
  (for-each (lambda (key name proc args)
              (if (member bench (list key "all"))
                  (let ((tr (measure (lambda () (apply proc args)))))
                    (display version) (display " ; ") (display name) (display " ; ")
                    (display (inexact->exact (round (car tr)))) (display " ; ") (write (cdr tr)) (newline))))
            '("floats" "matrices" "integers" "trapezoids")
            '("floats (Horner , sigmoid)" "product of matrices 200x200" "integers (Syracuse)" "trapezoids")
            (list bench-float bench-matrix bench-integer bench-trapezoid)
            '((20000000) (200 20) (1000000) (20000000))))
