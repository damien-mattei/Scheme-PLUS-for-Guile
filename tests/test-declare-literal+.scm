;; Translated from Scheme+ for Racket (examples/test-declare-literal+.rkt) for Guile : the checks of rackunit are written with SRFI 64
;; (tests/rackunit.scm) ; run them with tests/run-tests.sh


;; Test of declare-literal : (declare-literal op ...) tells the parser of Scheme+ to leave op as it is written , it is
;; no more an operator for it , because it belongs to the syntax of an other macro (in Racket : the -> of _fun in its
;; FFI ; here : a macro of this file whose literal is ->).

;; Author: Damien Mattei

(define-module (tests test-declare-literal))

  (use-modules
	(Scheme+)
	(tests rackunit)
	((SRFI-105 SRFI-105-curly-infix) #:select (curly-infix-read set-annot-flag! set-annot-on-read! process-annotation-pragma))
	((Scheme+ parser-declarations) #:select (verify-if-declaration-for-parser-then-store-it reset-declarations-for-parser!))
	((Scheme+ infix-with-precedence-to-prefix) #:select (use-pratt-parser? !*prec-generic-infix-parser-prepare-runtime))
	((srfi srfi-1) #:select (last)))

  (declare-literal ->) ; the parser of Scheme+ leaves the -> of the macro arrow as it is written

  ;; 1. a macro whose syntax has the literal -> : (arrow -> x) is kept , not read (-> arrow x)
  (define-syntax arrow
    (syntax-rules (->)
      ((_ -> x) (list 'arrow x))))

  {r <+ (arrow -> 5)}
  (check-equal? r '(arrow 5))


  ;; (list-set l i x) of Racket : a copy of the list l with x at the index i
  (define (list-set l i x)
    (if (= i 0)
	(cons x (cdr l))
	(cons (car l) (list-set (cdr l) (- i 1) x))))


  ;; 2. the parser of the execution (used by the REPL) : the macro declare-literal written at the top of this file has
  ;; given -> to it , so (g -> h) is parsed as (g foo h) , with the two engines ; the other operators do not change
  ;; (before the readings below , which forget the declarations of this file , as for a new file)
  (define (parse-at-execution terms pratt?)
    (parameterize ((use-pratt-parser? pratt?))
      (!*prec-generic-infix-parser-prepare-runtime terms (lambda (op a b) (list op a b)))))

  (for-each (lambda (pratt?)
	      (define unknown (parse-at-execution '(g foo h) pratt?)) ; (... (list g foo h) ...)
	      (check-equal? (parse-at-execution '(g -> h) pratt?)
			    (list (car unknown)
				  (list-set (cadr unknown) 2 '->)
				  (caddr unknown)))
	      (check-equal? (parse-at-execution '(x := y + 1) pratt?) '(:= x (+ y 1))))
	    (list #t #f))


  ;; the reading of a text by the reader SRFI 105 , as for a file : the declarations of the parser are reset at the
  ;; beginning , the pragmas and the declarations are processed as by curly-infix2prefix4guile.scm ; with the Pratt
  ;; parser (by default) or with the original engine of Scheme+
  (define (read-text text pratt?)
    (set-annot-flag! #f)
    (set-annot-on-read! #f)
    (reset-declarations-for-parser!)
    (parameterize ((use-pratt-parser? pratt?))
      (let ((in (open-input-string text)))
	(let loop ((acc '()))
	  (define result (curly-infix-read in "test.scm"))
	  (cond ((eof-object? result) (reverse acc))
		((process-annotation-pragma result) (loop acc))
		((verify-if-declaration-for-parser-then-store-it result) (loop acc))
		(else (loop (cons result acc))))))))

  ;; the last form read
  (define (last-form text pratt?)
    (last (read-text text pratt?)))

  ;; the same result with the two engines
  (define (check-reading text expected)
    (check-equal? (last-form text #t) expected)
    (check-equal? (last-form text #f) expected))

  (define with-literal "(declare-literal ->) ")
  (define with-literals "(declare-literal -> ×) ")
  (define without-literal "")


  ;; 3. a form between parenthesis with an operator in the middle : infix , except for a literal
  (check-reading (string-append without-literal "{x <+ (g -> h)}") '(<+ x (-> g h)))
  (check-reading (string-append with-literal "{x <+ (g -> h)}") '(<+ x (g -> h)))
  (check-reading (string-append with-literal "{r <+ (arrow -> 5)}") '(<+ r (arrow -> 5)))
  ;; the first element is a procedure of the text : (f -> 5) is a call of f , not (-> f 5)
  (check-reading (string-append without-literal "(define (f x) x) {s <+ (f -> 5)}") '(<+ s (-> f 5)))
  (check-reading (string-append with-literal "(define (f x) x) {s <+ (f -> 5)}") '(<+ s (f -> 5)))

  ;; 4. a declared arithmetic operator is also a literal ; the other operators do not change
  (check-reading (string-append without-literal "{z <+ (a × b)}") '(<+ z (× a b)))
  (check-reading (string-append with-literals "{z <+ (a × b)}") '(<+ z (a × b)))
  (check-reading (string-append with-literals "{y <+ 3 * 4 + 1}") '(<+ y (+ (* 3 4) 1)))

  ;; 5. the simple rule of SRFI 105 stays : {a op b} is (op a b)
  (check-reading (string-append with-literal "{a -> b}") '(-> a b))

  ;; 6. a literal is like an unknown symbol : the expression is parsed at the execution , as {x <+ a foo b}
  (check-equal? (last-form (string-append with-literal "{x <+ a -> b}") #t)
		(let ((unknown (last-form (string-append without-literal "{x <+ a foo b}") #t)))
		  (list (car unknown)
			(list-set (cadr unknown) 4 '->) ; (list x <+ a foo b) --> (list x <+ a -> b)
			(caddr unknown))))

  ;; 7. the declaration acts only on the text where it is written : the next text read starts without literal
  (check-equal? (last-form (string-append with-literal "{x <+ (g -> h)}") #t) '(<+ x (g -> h)))
  (check-equal? (last-form (string-append without-literal "{x <+ (g -> h)}") #t) '(<+ x (-> g h)))

  ;; 8. with the type annotation
  (check-equal? (last-form (string-append with-literal "ANNOTATION-ON {x <+ (g -> h)}") #t) '(<+ x (g -> h)))

  ;; 9. the forms of Qi (a library of Racket) do not change
  (check-reading (string-append with-literal "{w <+ (f ~> g)}") '(<+ w (~> f g)))
  (check-reading (string-append with-literal "{v <+ (<< + 0)}") '(<+ v (<< + 0)))
  (check-reading (string-append with-literal "{u <+ (-< add1 sub1)}") '(<+ u (-< add1 sub1)))
