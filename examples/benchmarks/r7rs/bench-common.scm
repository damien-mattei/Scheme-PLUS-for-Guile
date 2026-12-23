;; bench-common.scm : what the R7RS benchmarks in Scheme and in Scheme+ share : the measure (the median of 3 elapsed times in ms ,
;; after a warm-up) , printed with the check of the result.
;; Author: Damien Mattei

(define-module (bench-common)
  #:export (run-benchmark run-times hide random-vector sorted? build-vector))

(define (collect-garbage) (gc))
(define (milliseconds) (/ (* 1000. (get-internal-real-time)) internal-time-units-per-second))
(define (build-vector n f) ; as the one of Racket
  (let ((v (make-vector n 0)))
    (do ((i 0 (+ i 1))) ((= i n) v) (vector-set! v i (f i)))))

(define (run-times n thunk) ; calls thunk n times , gives its last result
  (let loop ((i 1))
    (if (< i n)
        (begin (thunk) (loop (+ i 1)))
        (thunk))))

;; gives x , without making it easy for a compiler to know it (from the benchmarks of Larceny)
(define hidden (vector (lambda (x) x) (lambda (x) (list x))))
(define (hide x) ((vector-ref hidden (if (vector? hidden) 0 1)) x))

(define (random-vector n max) ; n integers from 0 to max - 1 , always the same (the generator of Park and Miller)
  (let ((v (make-vector n 0)))
    (let loop ((i 0) (seed 1))
      (if (< i n)
          (let* ((s (- (* 16807 (remainder seed 127773)) (* 2836 (quotient seed 127773))))
                 (s (if (> s 0) s (+ s 2147483647))))
            (vector-set! v i (modulo s max))
            (loop (+ i 1) s))
          v))))

(define (sorted? v)
  (let loop ((i 1))
    (or (>= i (vector-length v))
        (and (<= (vector-ref v (- i 1)) (vector-ref v i)) (loop (+ i 1))))))

(define (median3 a b c) (max (min a b) (min (max a b) c)))

(define (elapsed thunk)
  (collect-garbage)
  (let ((t0 (milliseconds)))
    (thunk)
    (- (milliseconds) t0)))

;; one line : version ; benchmark ; time ; result (a number , or ok)
(define (run-benchmark name version thunk ok?)
  (let* ((r (thunk)) ; the warm-up
         (a (elapsed thunk)) (b (elapsed thunk)) (c (elapsed thunk)))
    (display version) (display " ; ") (display name) (display " ; ")
    (display (inexact->exact (round (median3 a b c)))) (display " ; ")
    (display (cond ((not (ok? r)) "WRONG RESULT") ((number? r) r) (else "ok")))
    (newline)))
