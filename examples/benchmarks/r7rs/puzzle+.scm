;; puzzle : Forest Baskett's puzzle : vectors of booleans , loops , escapes by call/cc.
;; One of the R7RS benchmarks of Larceny , https://github.com/larcenists/larceny (test/Benchmarking/R7RS) , used too by
;; https://github.com/ecraven/r7rs-benchmarks , based on the Gabriel and Gambit benchmarks. Originally written in Pascal by Forest Baskett.
;; Changes : the parameters are in the program , not read in a file ; when for an if without else.
;; This is the version in Scheme+ , with the type annotation ; the one in Scheme is in puzzle.scm.
;; To see the code produced : <path of Scheme+ for Guile>/curly-infix2prefix4guile.scm puzzle+.scm

(use-modules (Scheme+) (bench-common))
ANNOTATION-ON

(define size 511)
(define classmax 3)
(define typemax 12)

(define *iii* 0)
(define *kount* 0)
(define *d* 8)

(type #(fixnum?) *piececount*)
(type #(ℕ) *class* *piecemax*)
(type #(boolean?) *puzzle*)
(type #(#(boolean?)) *p*)

(define *piececount* (make-vector {classmax + 1} 0))
(define *class* (make-vector {typemax + 1} 0))
(define *piecemax* (make-vector {typemax + 1} 0))
(define *puzzle* (make-vector {size + 1} #f))
(define *p* (build-vector {typemax + 1} (lambda (i) (make-vector {size + 1} #f))))

(define (fit i j)
  (type ℕ i j)
  {end <+ *piecemax*[i]}
  {k <+ 0}
  (type ℕ k)
  (while {k <= end and not({*p*[i][k] and *puzzle*[j + k]})}
    {k := k + 1})
  {k > end})

(define (place i j)
  (type ℕ i j k)
  {end <+ *piecemax*[i]}
  (for ({k <+ 0} {k <= end} {k := k + 1})
    (when {*p*[i][k]}
      {*puzzle*[j + k] := #t}))
  {*piececount*[*class*[i]] := *piececount*[*class*[i]] - 1}
  {k <+ j}
  (type ℕ k)
  (while {k <= size and *puzzle*[k]}
    {k := k + 1})
  (if {k > size} 0 k))

(define (puzzle-remove i j)
  (type ℕ i j k)
  {end <+ *piecemax*[i]}
  (for ({k <+ 0} {k <= end} {k := k + 1})
    (when {*p*[i][k]}
      {*puzzle*[j + k] := #f}))
  {*piececount*[*class*[i]] := *piececount*[*class*[i]] + 1})

(type ((ℕ) procedure? (ℕ ℕ)) place)

(def (trial j)
  (type ℕ i j)
  {k <+ 0}
  (type ℕ k)
  (for ({i <+ 0} {i <= typemax} {i := i + 1})
    (when {*piececount*[*class*[i]] ≠ 0 and (fit i j)}
      {k := (place i j)}
      (if {(trial k) or k = 0}
          then
            {*kount* := *kount* + 1}
            (return #t)
          else
            (puzzle-remove i j))))
  {*kount* := *kount* + 1}
  #f)

(define (definePiece iclass ii jj kk)
  (type ℕ iclass ii jj kk i j k index)
  {index <+ 0}
  (for ({i <+ 0} {i <= ii} {i := i + 1})
    (for ({j <+ 0} {j <= jj} {j := j + 1})
      (for ({k <+ 0} {k <= kk} {k := k + 1})
        {index := i + *d* * (j + *d* * k)}
        {*p*[*iii*][index] := #t})))
  {*class*[*iii*] := iclass}
  {*piecemax*[*iii*] := index}
  (when {*iii* ≠ typemax}
    {*iii* := *iii* + 1}))

(define (start size)
  (type ℕ size i j k m)
  {*kount* := 0}
  (for ({m <+ 0} {m <= size} {m := m + 1})
    {*puzzle*[m] := #t})
  (for ({i <+ 1} {i <= 5} {i := i + 1})
    (for ({j <+ 1} {j <= 5} {j := j + 1})
      (for ({k <+ 1} {k <= 5} {k := k + 1})
        {*puzzle*[i + *d* * (j + *d* * k)] := #f})))
  (for ({i <+ 0} {i <= typemax} {i := i + 1})
    (for ({m <+ 0} {m <= size} {m := m + 1})
      {*p*[i][m] := #f}))
  {*iii* := 0}
  (definePiece 0 3 1 0)
  (definePiece 0 1 0 3)
  (definePiece 0 0 3 1)
  (definePiece 0 1 3 0)
  (definePiece 0 3 0 1)
  (definePiece 0 0 1 3)

  (definePiece 1 2 0 0)
  (definePiece 1 0 2 0)
  (definePiece 1 0 0 2)

  (definePiece 2 1 1 0)
  (definePiece 2 1 0 1)
  (definePiece 2 0 1 1)

  (definePiece 3 1 1 1)

  {*piececount*[0] := 13}
  {*piececount*[1] := 3}
  {*piececount*[2] := 1}
  {*piececount*[3] := 1}
  {m0 <+ *d* * (*d* + 1) + 1}
  {n <+ 0}
  (if (fit 0 m0)
      {n := (place 0 m0)}
      (display "Error."))
  (if (trial n) *kount* #f))

(run-benchmark "puzzle" "Scheme+"
  (lambda () (run-times 400 (lambda () (start (hide 511)))))
  (lambda (r) {r = 2005}))
