;; ray : ray tracing of a scene of spheres : floats , small vectors , square roots.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks. Translated to Scheme from the book ANSI Common Lisp of Paul Graham , example 9.8.
;; Changes : the colors are added instead of being written in a file ,
;; that would measure the output ; the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in ray.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm ray+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define (make-point x y z)
  (vector x y z))

(type ((flonum?) procedure? (#(flonum?))) point-x point-y point-z)

(define (point-x p) (type #(flonum?) p) {p[0]})
(define (point-y p) (type #(flonum?) p) {p[1]})
(define (point-z p) (type #(flonum?) p) {p[2]})

(type ((ℝ⁺) procedure? (flonum?)) sq)

(define (sq x) (type flonum? x) {x * x})

(type ((ℝ⁺) procedure? (flonum? flonum? flonum?)) mag)

(define (mag x y z)
  (type flonum? x y z)
  (sqrt {(sq x) + (sq y) + (sq z)}))

(define (unit-vector x y z)
  (type flonum? x y z)
  {d <+ (mag x y z)}
  (make-point {x / d} {y / d} {z / d}))

(type ((ℝ⁺) procedure? (#(flonum?) #(flonum?))) distance)

(define (distance p1 p2)
  (mag {(point-x p1) - (point-x p2)}
       {(point-y p1) - (point-y p2)}
       {(point-z p1) - (point-z p2)}))

(define (minroot a b c)
  (type flonum? a b c)
  (if (zero? a)
      {(- c) / b}
      else
        {disc <+ (sq b) - 4.0 * a * c}
        (if (negative? disc)
            #f
            else
              {discrt <+ (sqrt disc)}
              (type flonum? discrt)
              {minus-b <+ (- b)}
              {two-a <+ 2.0 * a}
              (min {(minus-b + discrt) / two-a}
                   {(minus-b - discrt) / two-a}))))

(define *world* '())

(define eye (make-point 0.0 0.0 200.0))

(define (tracer res) ; the original writes the colors in a file : here their sum
  (type ℕ res)
  {extent <+ res * 100}
  {sum <+ 0}
  (for ({y <+ 0} {y < extent} {y := y + 1})
    (for ({x <+ 0} {x < extent} {x := x + 1})
      {sum := sum + (color-at {-50.0 + (exact->inexact x) / (exact->inexact res)}
                              {-50.0 + (exact->inexact y) / (exact->inexact res)})}))
  sum)

(define (color-at x y)
  (type flonum? x y)
  {ray <+ (unit-vector {x - (point-x eye)} {y - (point-y eye)} (- (point-z eye)))}
  (inexact->exact (round {(sendray eye ray) * 255.0})))

(type ((flonum?) procedure? (vector? vector?)) sendray)

(define (sendray pt ray)
  {x <+ (first-hit pt ray)}
  {s <+ x[0]}
  {int <+ x[1]}
  (if s
      {(lambert s int ray) * (surface-color s)}
      0.0))

(define (first-hit pt ray)
  {lst <+ *world*}
  {surface <+ #f}
  {hit <+ #f}
  {dist <+ 1e308}
  (while (not (null? lst))
    {s <+ (car lst)}
    {h <+ (intersect s pt ray)}
    (when h
      {d <+ (distance h pt)}
      (when {d < dist}
        {surface := s}
        {hit := h}
        {dist := d}))
    {lst := (cdr lst)})
  (vector surface hit))

(type ((flonum?) procedure? (vector? vector? vector?)) lambert)

(define (lambert s int ray)
  {n <+ (normal s int)}
  (max 0.0
       {(point-x ray) * (point-x n) + (point-y ray) * (point-y n) + (point-z ray) * (point-z n)}))

(define (make-sphere color radius center)
  (vector color radius center))

(type ((flonum?) procedure? (vector?)) sphere-color sphere-radius surface-color)

(define (sphere-color s) (type vector? s) {s[0]})
(define (sphere-radius s) (type vector? s) {s[1]})
(define (sphere-center s) (type vector? s) {s[2]})

(define (defsphere x y z r c)
  {s <+ (make-sphere c r (make-point x y z))}
  {*world* := (cons s *world*)}
  s)

(define (surface-color s)
  (sphere-color s))

(define (intersect s pt ray)
  (sphere-intersect s pt ray))

(define (sphere-intersect s pt ray)
  {xr <+ (point-x ray)}
  {yr <+ (point-y ray)}
  {zr <+ (point-z ray)}
  {c <+ (sphere-center s)}
  {n <+ (minroot
          {(sq xr) + (sq yr) + (sq zr)}
          {2.0 * (((point-x pt) - (point-x c)) * xr
                  + ((point-y pt) - (point-y c)) * yr
                  + ((point-z pt) - (point-z c)) * zr)}
          {(sq {(point-x pt) - (point-x c)})
           + (sq {(point-y pt) - (point-y c)})
           + (sq {(point-z pt) - (point-z c)})
           - (sq (sphere-radius s))})}
  (type flonum? n) ; or #f , tested below
  (if n
      (make-point {(point-x pt) + n * xr}
                  {(point-y pt) + n * yr}
                  {(point-z pt) + n * zr})
      #f))

(define (normal s pt)
  (sphere-normal s pt))

(define (sphere-normal s pt)
  {c <+ (sphere-center s)}
  (unit-vector {(point-x c) - (point-x pt)}
               {(point-y c) - (point-y pt)}
               {(point-z c) - (point-z pt)}))

(define (ray-test res)
  {*world* := '()}
  (defsphere 0.0 -300.0 -1200.0 200.0 0.8)
  (defsphere -80.0 -150.0 -1200.0 200.0 0.7)
  (defsphere 70.0 -100.0 -1200.0 200.0 0.9)
  (for ({x <+ -2} {x <= 2} {x := x + 1})
    (for ({z <+ 2} {z <= 7} {z := z + 1})
      (defsphere {(exact->inexact x) * 200.0}
                 300.0
                 {(exact->inexact z) * -400.0}
                 40.0
                 0.75)))
  (tracer res))

(run-benchmark "ray" "Scheme+"
  (lambda () (run-times 40 (lambda () (ray-test (hide 1)))))
  (lambda (r) {r > 0}))
