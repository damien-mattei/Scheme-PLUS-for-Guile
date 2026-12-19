;; Matrix  based on vector of vectors
;; Author: Damien Mattei

;; Guile version , translated from examples/racket/matrix-by-vectors+.rkt of Scheme+ for Racket (by the way of the
;; version of Scheme+ for CHICKEN) : no GOOPS , the matrix is a record and its operators are overloaded by Scheme+
;; parsed by the Makefile of this directory (make) in parsed_files_directory/matrix-by-vectors+.scm , the module
;; (matrix-by-vectors+) is then found with guile -L parsed_files_directory (the name of a module of Guile is the one of
;; its file)
;; use: (use-modules (Scheme+) (matrix-by-vectors+))   (* and · are overloaded here for the matrices : they replace the
;; * of Guile and the · of Scheme+)
;; Differences with Racket : struct is define-record-type , vector-map is the one of R7RS (without the index of SRFI 43) ,
;; a new variable is defined by <+ (in Racket <- defines it when it is not yet defined).

(define-module (matrix-by-vectors+)
  #:use-module (Scheme+)
  #:use-module (Scheme+ array)
  #:use-module ((scheme base) #:select (vector-map)) ; R7RS : without the index of SRFI 43
  #:use-module (srfi srfi-9) ; define-record-type
  #:export (matrix-vect
	    matrix-vect?
	    matrix-vect-v
	    dim-matrix-vect
	    multiply-matrix-matrix
	    multiply-matrix-vector
	    matrix-vect-ref
	    matrix-vect-set!
	    matrix-vect-line-ref
	    matrix-vect-line-set!
	    create-matrix-vect-by-function
	    vector->matrix-column
	    matrix-column->vector
	    display-matrix-vect)
  #:replace (* ·)) ; the * and · overloaded by overload-operator (Scheme+) , in place of the * of Guile and the · of Scheme+

;; the type annotation (as in matrix-by-vectors+.rkt of Scheme+ for Racket) : v[lin][col] of a vector of vectors is
;; specialized for vectors when the module is parsed
ANNOTATION-ON

(define-record-type <matrix-vect> ;; matrix based on vector of vectors
  (matrix-vect v)
  matrix-vect?
  (v matrix-vect-v))

(define (display-matrix-vect M)
  (when (not (matrix-vect? M))
    (error "argument is not of type matrix"))
  (display (matrix-vect-v M))
  (newline))

(define (create-matrix-vect-by-function fct lin col)
  (matrix-vect (create-vector-2d fct lin col)))

;; return the number of lines and columns
(define (dim-matrix-vect M)
  (when (not (matrix-vect? M))
    (error "argument is not of type matrix"))
  (type vector? v {v[]}) ; a vector of vectors : v[lin][col] is specialized for vectors
  {v <+ (matrix-vect-v M)}
  {lin <+ (vector-length v)}
  {col <+ (vector-length v[0])}
  (values lin col))

(define (multiply-matrix-matrix M1 M2)
  {(n1 p1) <+ (dim-matrix-vect M1)}
  {(n2 p2) <+ (dim-matrix-vect M2)}
  (type ℕ p1) ; the test {k < p1} of the loop below is typed
  (when {p1 ≠ n2} (error "matrix-by-vectors.* : matrix product impossible, incompatible dimensions"))
  (type vector? v1 v2 {v1[]} {v2[]}) ; vectors of vectors : v1[i][k] and v2[k][j] are specialized for vectors
  ;; the elements are reals : the product below is typed (the overload of * holds for the whole module : without these
  ;; types each * would go through it)
  (type ℝ {v1[][]} {v2[][]})
  {v1 <+ (matrix-vect-v M1)}
  {v2 <+ (matrix-vect-v M2)}
  (define (res i j)
    {sum <+ 0.0} ; a flonum from the start (with the exact 0 the sum would not be typed)
    (type ℕ i j k)
    (type ℝ sum)
    (for ({k <+ 0} {k < p1} {k <- k + 1})
	 {sum <- sum + v1[i][k] * v2[k][j]})
    sum)
  {v <+ (create-vector-2d res n1 p2)}
  (matrix-vect v))

;; the overloading of Scheme+ : M1 * M2 and M1 · M2 , binary overloads , return a matrix (the #:replace of the module
;; header has already created a local * and a local ·)
(overload-operator * (guile) multiply-matrix-matrix (matrix-vect? matrix-vect?)) ; the original * of the module (guile)
(overload-operator · (Scheme+ multiply) multiply-matrix-matrix (matrix-vect? matrix-vect?)) ; the original · of Scheme+

(define (vector->matrix-column v)
  (matrix-vect (vector-map (lambda (x) (make-vector 1 x))
			   v)))

(define (matrix-column->vector Mc)
  {v <+ (matrix-vect-v Mc)}
  (vector-map (lambda (v2)
		(type vector? v2) ; a line of the column matrix
		{v2[0]})
	      v))

(define (multiply-matrix-vector M v) ;; args: matrix ,vector ;  return vector
  (type matrix-vect? M Mc) ; {M * Mc} calls multiply-matrix-matrix directly (overload-operator * above)
  {Mc <+ (vector->matrix-column v)}
  (matrix-column->vector {M * Mc}))

;; M * v and M · v , binary overloads , return a vector
(overload-operator * multiply-matrix-vector (matrix-vect? vector?))
(overload-operator · multiply-matrix-vector (matrix-vect? vector?))

(define (matrix-vect-ref M lin col)
  (type vector? v {v[]}) ; a vector of vectors : v[lin][col] is specialized for vectors
  (type ℕ lin col)
  {v <+ (matrix-vect-v M)}
  {v[lin][col]})

(define (matrix-vect-set! M lin col x)
  (type vector? v {v[]})
  (type ℕ lin col)
  {v <+ (matrix-vect-v M)}
  {v[lin][col] <- x})

(define (matrix-vect-line-ref M lin)
  (type vector? v {v[]})
  (type ℕ lin)
  {v <+ (matrix-vect-v M)}
  {v[lin]})

(define (matrix-vect-line-set! M lin vect-line)
  (type vector? v {v[]})
  (type ℕ lin)
  {v <+ (matrix-vect-v M)}
  {v[lin] <- vect-line})

;; the square brackets of the matrices , for the programs that use this module : M[i j] and M[i]
(overload-square-brackets matrix-vect-ref matrix-vect-set!  (matrix-vect? number? number?))
(overload-square-brackets matrix-vect-line-ref matrix-vect-line-set! (matrix-vect? number?))
