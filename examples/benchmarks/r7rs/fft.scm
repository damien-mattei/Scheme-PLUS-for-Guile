;; fft : the fast Fourier transform : floats in vectors , sines and cosines.
;; Author: Damien Mattei
;; This is the version in Scheme ; the one in Scheme+ is in fft+.scm.

(use-modules (bench-common))

;; the discrete Fourier transform in place of the complex numbers re[i] + i im[i] , their number is a power of 2
(define (fft! re im)
  (let ((n (vector-length re)))

    ;; the elements in the order of their index with its bits reversed : j is the reversed index of i
    (let loop ((i 1) (j 0))
      (when (< i n)
        (let carry ((bit (quotient n 2)) (j j))
          (if (>= j bit)
              (carry (quotient bit 2) (- j bit))
              (let ((j (+ j bit)))
                (when (< i j)
                  (let ((r (vector-ref re i)) (m (vector-ref im i)))
                    (vector-set! re i (vector-ref re j))
                    (vector-set! im i (vector-ref im j))
                    (vector-set! re j r)
                    (vector-set! im j m)))
                (loop (+ i 1) j))))))

    ;; the transforms of len elements from those of len / 2 elements
    (do ((len 2 (* 2 len)))
        ((> len n))
      (let ((half (quotient len 2))
            (angle (/ -6.283185307179586 (exact->inexact len))))
        (do ((k 0 (+ k 1)))
            ((= k half))
          (let ((wr (cos (* angle (exact->inexact k))))
                (wi (sin (* angle (exact->inexact k)))))
            (do ((i k (+ i len)))
                ((>= i n))
              (let* ((j (+ i half))
                     (xr (vector-ref re j))
                     (xi (vector-ref im j))
                     (tr (- (* wr xr) (* wi xi)))
                     (ti (+ (* wr xi) (* wi xr)))
                     (ur (vector-ref re i))
                     (ui (vector-ref im i)))
                (vector-set! re i (+ ur tr))
                (vector-set! im i (+ ui ti))
                (vector-set! re j (- ur tr))
                (vector-set! im j (- ui ti))))))))))

;; 3 periods of a cosine on n points : the element 3 of its transform is n / 2
(define (signal n)
  (build-vector n (lambda (t) (cos (/ (* 18.84955592153876 (exact->inexact t)) (exact->inexact n))))))

(define (test s)
  (let ((re (vector-copy s))
        (im (make-vector (vector-length s) 0.0)))
    (fft! re im)
    (vector-ref re 3)))

(define s0 (signal 4096))

(run-benchmark "fft" "Scheme"
  (lambda () (run-times 400 (lambda () (test (hide s0)))))
  (lambda (r) (< (abs (- r 2048.0)) 0.1)))
