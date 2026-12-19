;; test-loops+.scm : the loops for , while and do ... while of Scheme+ in a program with ANNOTATION-ON , and the pragmas
;; LOOPS-OFF , LOOPS-ON : these
;; loops are translated into loops with arguments ((SRFI-105 loops)) , the same loops after LOOPS-OFF are not : the results
;; must be the same

;; Damien Mattei

;; Copyright 2026 Damien MATTEI

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

(define-module (tests test-loops))

(use-modules (Scheme+) (tests rackunit) (SRFI-105 loops))

ANNOTATION-ON

(define (while-on n)
  {k <+ 0}
  {s <+ 0}
  (while {k < n}
    {s := s + k}
    {k := k + 1})
  (list k s))

(define (for-on n)
  {k <+ 7}
  {s <+ 0.0}
  (for ({k <+ 0} {k < n} {k := k + 1}) ; another k
    {s := s + 0.5})
  (list k s))

(define (do-while-on n) ; one turn at least
  {k <+ 0}
  (do
    {k := k + 1}
   while {k < n})
  k)

(define (fibonacci-on n) ; the order of the assignments
  {a <+ 0}
  {b <+ 1}
  (for ({i <+ 0} {i < n} {i := i + 1})
    {t <+ a + b}
    {a := b}
    {b := t})
  (list a b))

(define (nested-on n)
  {s <+ 0}
  (for ({i <+ 0} {i < n} {i := i + 1})
    {j <+ 0}
    (while {j < i}
      {s := s + j}
      {j := j + 1}))
  s)

(def (position-on v x) ; return leaves the procedure in the middle of a loop
  {i <+ 0}
  (while {i < (vector-length v)}
    (when {v[i] = x} (return i))
    {i := i + 1})
  #f)

(define (break-continue-on n) ; never translated
  {s <+ 0}
  (for ({i <+ 0} {i < n} {i := i + 1})
    (when {i = 2} (continue))
    (when {i = 5} (break))
    {s := s + i})
  s)

(define (captured-on n) ; k is used by a lambda : it stays a variable modified by :=
  {k <+ 0}
  (define (get) k)
  {l <+ '()}
  (while {k < n}
    {l := (cons (get) l)}
    {k := k + 1})
  (list l (get)))

(define (conditional-on n) ; e is modified in a when
  {k <+ 0}
  {e <+ 0}
  (while {k < n}
    (when (even? k) {e := e + 1})
    {k := k + 1})
  (list k e))

(define (while-off n)
  LOOPS-OFF
  {k <+ 0}
  {s <+ 0}
  (while {k < n}
    {s := s + k}
    {k := k + 1})
  (list k s))

(define (for-off n)
  LOOPS-OFF
  {k <+ 7}
  {s <+ 0.0}
  (for ({k <+ 0} {k < n} {k := k + 1}) ; another k
    {s := s + 0.5})
  (list k s))

(define (do-while-off n)
  LOOPS-OFF ; one turn at least
  {k <+ 0}
  (do
    {k := k + 1}
   while {k < n})
  k)

(define (fibonacci-off n)
  LOOPS-OFF ; the order of the assignments
  {a <+ 0}
  {b <+ 1}
  (for ({i <+ 0} {i < n} {i := i + 1})
    {t <+ a + b}
    {a := b}
    {b := t})
  (list a b))

(define (nested-off n)
  LOOPS-OFF
  {s <+ 0}
  (for ({i <+ 0} {i < n} {i := i + 1})
    {j <+ 0}
    (while {j < i}
      {s := s + j}
      {j := j + 1}))
  s)

(def (position-off v x)
  LOOPS-OFF ; return leaves the procedure in the middle of a loop
  {i <+ 0}
  (while {i < (vector-length v)}
    (when {v[i] = x} (return i))
    {i := i + 1})
  #f)

(define (break-continue-off n)
  LOOPS-OFF ; never translated
  {s <+ 0}
  (for ({i <+ 0} {i < n} {i := i + 1})
    (when {i = 2} (continue))
    (when {i = 5} (break))
    {s := s + i})
  s)

(define (captured-off n)
  LOOPS-OFF ; k is used by a lambda : it stays a variable modified by :=
  {k <+ 0}
  (define (get) k)
  {l <+ '()}
  (while {k < n}
    {l := (cons (get) l)}
    {k := k + 1})
  (list l (get)))

(define (conditional-off n)
  LOOPS-OFF ; e is modified in a when
  {k <+ 0}
  {e <+ 0}
  (while {k < n}
    (when (even? k) {e := e + 1})
    {k := k + 1})
  (list k e))

(define-syntax check-both ; the result expected , with and without the translation
  (syntax-rules ()
    ((_ expected on off arg ...)
     (begin
       (check-equal? (on arg ...) expected)
       (check-equal? (off arg ...) expected)))))

(check-both '(5 10) while-on while-off 5)
(check-both '(0 0) while-on while-off 0) ; no turn
(check-both '(7 2.0) for-on for-off 4)
(check-both 4 do-while-on do-while-off 4)
(check-both 1 do-while-on do-while-off 0)
(check-both '(55 89) fibonacci-on fibonacci-off 10)
(check-both 10 nested-on nested-off 5)
(check-both 2 position-on position-off (vector 4 5 6) 6)
(check-both #f position-on position-off (vector 4 5 6) 7)
(check-both 8 break-continue-on break-continue-off 10)
(check-both '((2 1 0) 3) captured-on captured-off 3)
(check-both '(5 3) conditional-on conditional-off 5)

;; LOOPS-OFF until LOOPS-ON , at the top of the file
LOOPS-OFF
(define (off-then n) {k <+ 0} (while {k < n} {k := k + 2}) k)
LOOPS-ON
(define (on-again n) {k <+ 0} (while {k < n} {k := k + 2}) k)
(check-both 6 on-again off-then 5)
(check-equal? 'LOOPS-OFF (string->symbol "LOOPS-OFF")) ; quoted : a datum

;; the translation itself
(define loop-of-k '(define (f n) (<+ k 0) (while (< k n) (:= k (+ k 1))) k))
(check-equal? (translate-loops loop-of-k #f)
              '(define (f n) (<+ k 0) (let $loop$ (($k$ k)) (if (< $k$ n) ($loop$ (+ $k$ 1)) (set! k $k$))) k))
(check-equal? (translate-loops (list 'begin (string->symbol "LOOPS-OFF") loop-of-k) #f) (list 'begin loop-of-k))
