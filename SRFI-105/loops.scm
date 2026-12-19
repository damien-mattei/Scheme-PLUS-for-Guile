;; Translated from Scheme+ for Racket (SRFI-105/loops.rkt) for Guile : the same text in a library.

;; loops.rkt : the loops for , while and do ... while of Scheme+ translated into loops with arguments

;; This file is part of SRFI-105 for Scheme+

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

;; The macros for , while and do ... while of Scheme+ are loops without arguments : their variables are modified by set!
;; at each turn , which is slow in many compilers (the variable is put in a box). This pass , run after the type
;; annotation , gives these variables as arguments to the loop , as the do of R7RS does :
;;
;;   (while (fx< k n)                     (let $loop$ (($sum$ sum) ($k$ k))
;;     (:= sum (fl+ sum 1.0))      ->       (if (fx< $k$ n)
;;     (:= k (fx+ k 1)))                        ($loop$ (fl+ $sum$ 1.0) (fx+ $k$ 1))
;;                                              (begin (set! sum $sum$) (set! k $k$))))
;;
;; The decision is made for each variable. A variable v becomes an argument if :
;;   - v is defined in the procedure that contains the loop , with no lambda and no unknown form (a handler of errors ,
;;     let/ec ...) between its definition and the loop : when the loop is left by return or by an error , nobody can
;;     read v any more ;
;;   - the loop modifies v only by (:= v e) , (<- v e) , (← v e) or (set! v e) written directly in its body (or in the
;;     update of for) , not in an if , a when , an inner loop ... ;
;;   - no lambda written in the scope of v uses v.
;; The other variables are still modified by set!. A loop without any such variable , or that contains break or continue ,
;; is not changed : the macros of Scheme+ do the work as before.
;;
;; Known limit , the same as for the do of R7RS : a procedure called in the loop that keeps its continuation and goes
;; back to it several times finds the values of the variables at the time of the call.
;; As in the annotation , a form (f ...) whose head is not known is taken for a call of procedure ; a macro defined in
;; the same file is not (a variable written in its use is not translated).

(define-module (SRFI-105 loops)
  #:export (translate-loops loops-marker? annotation-on-region annotation-off-region))


;; ---------------------------------------------------------------- the regions

;; The loops are translated by default. The pragma LOOPS-OFF , written as ANNOTATION-OFF in the body of a module or of a
;; procedure (or at the top level of the file , before the module) , stops the translation in the rest of this body ,
;; LOOPS-ON starts it again ; at the end of the body the state of before comes back. The types are still used.
(define (loops-marker? s) (or (eq? s 'LOOPS-ON) (eq? s 'LOOPS-OFF)))

;; The loops are translated only in the regions ANNOTATION-ON : the annotation pass , that removes the pragmas
;; ANNOTATION-ON and ANNOTATION-OFF , leaves these markers instead. They are removed here.
(define annotation-on-region '$annotation-on$)
(define annotation-off-region '$annotation-off$)

(define (marker? s) (or (loops-marker? s) (eq? s annotation-on-region) (eq? s annotation-off-region)))


;; ---------------------------------------------------------------- tools on lists and symbols

(define (any? p l) (and (pair? l) (or (p (car l)) (any? p (cdr l)))))
(define (every? p l) (or (null? l) (and (p (car l)) (every? p (cdr l)))))
(define (keep p l) (cond ((null? l) '()) ((p (car l)) (cons (car l) (keep p (cdr l)))) (else (keep p (cdr l)))))
;; R7RS does not fix the order in which map and a call compute their elements and their arguments. The names of the loops
;; ($loop$ , $loop$2 ...) and the regions depend on it : each is map , and (ordered f a b) is (f a b) , in the order of the code
(define (each f l) (if (null? l) '() (let ((first (f (car l)))) (cons first (each f (cdr l))))))
(define-syntax ordered
  (syntax-rules ()
    ((_ f a b) (let* ((x a) (y b)) (f x y)))
    ((_ f a b c) (let* ((x a) (y b) (z c)) (f x y z)))))
(define (last-of l) (if (null? (cdr l)) (car l) (last-of (cdr l))))
(define (but-last l) (if (null? (cdr l)) '() (cons (car l) (but-last (cdr l)))))
(define (form? s head) (and (pair? s) (eq? (car s) head) (list? s)))

(define (occurs? sym s) ; sym written anywhere in s
  (cond ((pair? s) (or (occurs? sym (car s)) (occurs? sym (cdr s))))
        ((vector? s) (occurs? sym (vector->list s)))
        (else (eq? sym s))))

(define (symbols-of formals) ; the names bound by a list of parameters (a b) , (a . rest) , ((a 3) #:key c) , a
  (cond ((symbol? formals) (list formals))
        ((pair? formals)
         (append (cond ((symbol? (car formals)) (list (car formals)))
                       ((and (pair? (car formals)) (symbol? (caar formals))) (list (caar formals)))
                       (else '()))
                 (symbols-of (cdr formals))))
        (else '())))


;; ---------------------------------------------------------------- the forms of Scheme+

(define definition-operators '(<+ :+ ⥆))          ; (<+ v e) always defines v
(define assignment-operators '(:= <- ←))           ; (:= v e) modifies v , or defines it if it does not exist (Racket)
(define reversed-operators (cons (string->symbol "=:") '(-> → +> ⥅))) ; (=: is a keyword for some readers)
                                                         ; (-> e v)
(define slice-operators '(<-vector-vector* <-string-string*)) ; as := , v can be a variable
(define other-mutators '(:=> <v v> ⇜ ⇝ set!-values incf insert-set! append-tail-set! insert-tail-set!
                         $nfx$ $nfx$-rec !*prec !0 define-values))
(define lambdas '(lambda λ lambda+ lambda-x))
(define delayed '(case-lambda delay delay-force make-promise lazy thunk stream-cons stream-lambda cons-stream stream))
(define module-begin (string->symbol "#%module-begin")) ; (not readable by all the Schemes)
(define procedure-definers '(define def define+ def+ defrec)) ; (define (f x) ...)
(define (procedure-definer? h) ; and define/public , define/private ... of the classes of Racket
  (or (memq h procedure-definers) (and (symbol? h) (prefix? "define/" h))))
;; the forms that bind names written in their second element , and the ones that bind names anywhere
(define binding-forms '(let-values let*-values letrec-values receive let/ec let/cc match-let match-let* match-lambda))
(define other-binding-forms '(match match* class class* mixin unit define-values/invoke-unit syntax-case with-syntax))
(define sequences '(begin $>))
(define locals '($+> begin-def when unless and or begin0 repeat))

(define (prefix? string sym)
  (let ((n (symbol->string sym)) (l (string-length string)))
    (and (>= (string-length n) l) (string=? (substring n 0 l) string))))
(define (all-symbols s) (cond ((symbol? s) (list s)) ((pair? s) (append (all-symbols (car s)) (all-symbols (cdr s)))) (else '())))

(define (proc-definition? s) (and (pair? s) (procedure-definer? (car s)) (pair? (cdr s)) (pair? (cadr s)) (pair? (cddr s)) #t))
(define (proc-formals s) ; of (define (f x) ...) or of (define ((f x) y) ...)
  (let loop ((h (cadr s))) (if (pair? (car h)) (append (symbols-of (cdr h)) (loop (car h))) (symbols-of (cdr h)))))
(define (proc-name s) (let loop ((h (cadr s))) (if (pair? h) (loop (car h)) h)))

(define (named-let? s) (and (form? s 'let) (>= (length s) 3) (symbol? (cadr s)) (list? (caddr s))))
(define (let-form? s) ; let , let* , letrec , letrec* with a list of bindings (name init)
  (and (pair? s) (memq (car s) '(let let* letrec letrec*)) (list? s) (>= (length s) 3) (list? (cadr s))
       (every? (lambda (b) (and (pair? b) (symbol? (car b)) (pair? (cdr b)) (null? (cddr b)))) (cadr s))))
(define (while? s) (and (form? s 'while) (>= (length s) 2)))
(define (do-while? s) ; (do body ... while test)
  (and (form? s 'do) (>= (length s) 3) (eq? (last-of (but-last s)) 'while)
       (= 1 (length (keep (lambda (x) (eq? x 'while)) (cdr (but-last s))))))) ; (one while only)
(define (do-R7RS? s)
  (and (form? s 'do) (not (do-while? s)) (>= (length s) 3) (list? (cadr s)) (pair? (caddr s)) (list? (caddr s))
       (every? (lambda (b) (and (pair? b) (symbol? (car b)) (pair? (cdr b)) (list? b))) (cadr s))))
(define (for? s) (and (form? s 'for) (>= (length s) 2) (list? (cadr s)) (= 3 (length (cadr s)))))


;; the names defined by the statement s in the body where it is written ; bound? : is this name already bound ?
(define (defined-names s bound?)
  (cond ((not (and (pair? s) (list? s) (pair? (cdr s)))) '())
        ((memq (car s) definition-operators) (keep symbol? (but-last (cdr s))))
        ((proc-definition? s) (list (proc-name s)))
        ((and (memq (car s) '(define def define+ def+)) (symbol? (cadr s))) (list (cadr s)))
        ((and (eq? (car s) 'def) (pair? (cadr s))) (symbols-of (cadr s)))
        ((eq? (car s) 'declare) (keep symbol? (cdr s)))
        ((eq? (car s) 'define-values) (symbols-of (cadr s)))
        ((and (or (memq (car s) assignment-operators) (memq (car s) slice-operators)) (pair? (cddr s)))
         (keep (lambda (v) (and (symbol? v) (not (bound? v)))) (but-last (cdr s))))
        ((memq (car s) sequences) (apply append (map (lambda (x) (defined-names x bound?)) (cdr s))))
        (else '())))

;; (op v e) with one variable : the only assignment that becomes an argument of the loop
(define (simple-assignment? s)
  (and (pair? s) (or (eq? (car s) 'set!) (memq (car s) assignment-operators)) (list? s) (= 3 (length s)) (symbol? (cadr s))))

;; is v modified , or defined again , anywhere in s ? (an inner variable of the same name counts too : in doubt , yes)
(define (modifies? v s)
  (and (pair? s)
       (let ((h (car s)))
         (cond ((eq? h 'quote) #f)
               ((not (list? s)) (or (modifies? v (car s)) (modifies? v (cdr s))))
               ((and (or (eq? h 'set!) (memq h assignment-operators) (memq h definition-operators) (memq h slice-operators))
                     (pair? (cdr s)) (memq v (but-last (cdr s)))) #t)
               ((and (memq h reversed-operators) (pair? (cdr s)) (memq v (cdr s))) #t)
               ((and (memq h other-mutators) (occurs? v (cdr s))) #t)
               ((and (memq v (defined-names s (lambda (x) #t)))) #t)
               (else (any? (lambda (x) (modifies? v x)) s))))))

;; is v bound again in s (a definition , let* ...) ? the parameters of lambda , of (define (f x) ...) and the variables of let
;; do not count : rename knows them
(define (rebinds? v s)
  (and (pair? s)
       (let ((h (car s)))
         (cond ((eq? h 'quote) #f)
               ((not (list? s)) (or (rebinds? v (car s)) (rebinds? v (cdr s))))
               ((and (named-let? s) (eq? v (cadr s))) #t)
               ((and (or (and (let-form? s) (not (eq? h 'let))) (do-R7RS? s)) (memq v (symbols-of (cadr s)))) #t)
               ((and (memq h '(case-lambda let-values let*-values letrec-values receive for-each-in define-values match
                               let-syntax syntax-rules syntax-case match-lambda match-let define-record-type struct))
                     (occurs? v (cdr s))) #t)
               ((memq v (defined-names s (lambda (x) #t))) #t)
               ((and (symbol? h) (racket-for? h) (occurs? v (if (pair? (cdr s)) (cadr s) '()))) #t)
               (else (any? (lambda (x) (rebinds? v x)) s))))))

(define (racket-for? h) ; for/list , for/sum , for*/vector , for* ...
  (or (prefix? "for/" h) (prefix? "for*" h)))

;; does a lambda (or a form that keeps its code for later) written in s use the variable v ? the parameters and the
;; definitions of the same name in the lambda are other variables
(define (captured? v s macros)
  (let captured ((s s))
    (and (pair? s)
         (let ((h (car s)))
           (cond ((eq? h 'quote) #f)
                 ((not (list? s)) (or (captured (car s)) (captured (cdr s))))
                 ((and (memq h lambdas) (pair? (cdr s))) (and (not (memq v (symbols-of (cadr s)))) (uses-in-body? v (cons (cadr s) (cddr s)))))
                 ((proc-definition? s) (and (not (memq v (proc-formals s))) (uses-in-body? v (cons (cdr (cadr s)) (cddr s)))))
                 ((or (memq h delayed) (memq h macros)) (occurs? v (cdr s)))
                 ((memq h '(quasiquote $nfx$ $nfx$-rec)) (occurs? v (cdr s)))
                 (else (any? captured s)))))))

(define (uses-in-body? v body) ; v used in body , if the body does not define its own v
  (and (occurs? v body)
       (not (any? (lambda (s) (and (pair? s) (list? s) (memq v (defined-names s (lambda (x) #t)))))
                  (if (list? body) body '())))))


;; ---------------------------------------------------------------- the environment

;; an entry (name scope) : the variable can be translated , scope is the list of the forms where it is visible ;
;;          (name #f)    : the variable exists but can not be translated (outside of the procedure ...)
;; the special entry (#f #f) : after an unknown form , a name which is not in the environment may exist
(define (bind names scope env) (append (map (lambda (n) (list n scope)) names) env))
(define (block-all env) (map (lambda (e) (list (car e) #f)) env))
(define (unknown env) (cons '(#f #f) (block-all env))) ; in a form that binds names we do not know
(define (bound? v env) (or (assq v env) (assq #f env)))
(define (scope-of v env) (let ((e (assq v env))) (and e (cadr e))))


;; ---------------------------------------------------------------- simple expressions

;; the operations without any effect : the order of their computation does not matter
(define pure-operators
  '(+ - * / = < > <= >= abs min max quotient remainder modulo floor ceiling round truncate sqrt exp log sin cos tan atan
    square not vector-ref vector-length string-ref string-length car cdr exact->inexact inexact exact even? odd? zero?
    fl+ fl- fl* fl/ fl= fl< fl> fl<= fl>= flabs flmin flmax flsqrt flexp fllog flsin flcos fltan flatan flexpt flfloor
    flceiling flround fltruncate fx+ fx- fx* fx= fx< fx> fx<= fx>= fxquotient fxremainder fxmodulo fxabs fxmin fxmax
    fxdiv fxmod fxarithmetic-shift fx->fl fixnum->flonum ->fl
    orig-+ orig-- orig-* orig-/ orig-< orig-> orig-<= orig->= orig-=
    $bracket-apply$ $bracket-apply-vector$ $bracket-apply-vector-natural$ $bracket-apply-vector-integer$))

(define (pure? e)
  (cond ((pair? e) (or (eq? (car e) 'quote) (and (memq (car e) pure-operators) (list? e) (every? pure? (cdr e)))))
        (else #t)))


;; ---------------------------------------------------------------- the translation

;; code : a form , or a module (module name language form ...) ; options :
;;   assignment-defines? : #t if (:= v e) defines v when it does not exist (Racket)
;;   relink : called (relink new old) on each form written again , returns new (to keep the locations of the source)
;;   active? : #f if the code begins outside of the regions ANNOTATION-ON
(define (translate-loops code . options)

  (define assignment-defines? (or (null? options) (car options)))
  (define relink (if (and (pair? options) (pair? (cdr options))) (cadr options) (lambda (new old) new)))

  (define annotated? (or (null? options) (null? (cdr options)) (null? (cddr options)) (caddr options)))
  (define on? #t) ; LOOPS-ON

  (define (in-region thunk) ; gives back the state of before at the end of a body
    (let* ((annotated annotated?) (on on?) (result (thunk)))
      (set! annotated? annotated)
      (set! on? on)
      result))
  (define (set-region! marker)
    (cond ((loops-marker? marker) (set! on? (eq? marker 'LOOPS-ON)))
          (else (set! annotated? (eq? marker annotation-on-region)))))
  (define (without-markers l) (if (any? marker? l) (keep (lambda (s) (not (marker? s))) l) l))

  (define macros ; the macros defined in this code
    (let collect ((s code))
      (cond ((not (pair? s)) '())
            ((and (memq (car s) '(define-syntax define-syntax-rule define-simple-macro define-macro)) (pair? (cdr s)))
             (symbols-of (if (pair? (cadr s)) (list (car (cadr s))) (cadr s))))
            ((eq? (car s) 'quote) '())
            (else (append (collect (car s)) (collect (cdr s)))))))

  (define new-names '())
  (define (fresh base) ; a name that is not in the code : $k$ , $k$2 ...
    (let try ((i 1))
      (let ((name (string->symbol (string-append "$" base "$" (if (= i 1) "" (number->string i))))))
        (if (or (memq name new-names) (occurs? name code))
            (try (+ i 1))
            (begin (set! new-names (cons name new-names)) name)))))

  (define (rebuild new old) ; the same object if nothing has changed
    (if (and (= (length new) (length old)) (every? (lambda (p) (eq? (car p) (cdr p))) (map cons new old)))
        old
        (relink new old)))

  (define (names-defined s env)
    (defined-names s (lambda (v) (or (not assignment-defines?) (bound? v env)))))

  ;; an expression or a statement
  (define (walk s env)
    (cond
     ((not (and (pair? s) (list? s))) s)
     (else
      (let ((h (car s)))
        (cond
         ((memq h '(quote quasiquote define-syntax define-syntax-rule let-syntax letrec-syntax syntax syntax-rules
                    define-simple-macro define-macro require provide import export declare type)) s)
         ((memq h macros) s)
         ((memq h '(module module+ module*))
          (if (>= (length s) 3)
              (let ((l (if (eq? h 'module+) 2 3)))
                (rebuild (append (first-n s l) (walk-toplevel (after-n s l))) s))
              s))
         ((eq? h module-begin) (rebuild (cons h (walk-toplevel (cdr s))) s))
         ((for? s) (translate s 'for (car (cadr s)) (cadr (cadr s)) (caddr (cadr s)) (cddr s) env))
         ((while? s) (translate s 'while #f (cadr s) #f (cddr s) env))
         ((do-while? s) (translate s 'do #f (last-of s) #f (but-last (but-last (cdr s))) env))
         ((do-R7RS? s) ; (do ((v init step) ...) (test result ...) body ...)
          (let* ((scope (append (apply append (map cddr (cadr s))) (cddr s)))
                 (env2 (bind (map car (cadr s)) scope env)))
            (rebuild (ordered append (ordered list h
                                   (rebuild (each (lambda (b) (rebuild (ordered append (list (car b) (walk (cadr b) env))
                                                                              (each (lambda (x) (walk x env2)) (cddr b))) b))
                                                 (cadr s)) (cadr s))
                                   (rebuild (walk-body (caddr s) env2) (caddr s)))
                             (walk-body (cdddr s) env2))
                     s)))
         ((and (memq h lambdas) (pair? (cdr s)))
          (rebuild (append (list h (cadr s)) (walk-body (cddr s) (bind (symbols-of (cadr s)) (cdr s) (block-all env)))) s))
         ((proc-definition? s)
          (rebuild (append (list h (cadr s)) (walk-body (cddr s) (bind (proc-formals s) (cons (cdr (cadr s)) (cddr s)) (block-all env)))) s))
         ((eq? h 'case-lambda)
          (rebuild (cons h (each (lambda (c) (if (and (pair? c) (list? c))
                                                (rebuild (cons (car c) (walk-body (cdr c) (bind (symbols-of (car c)) (cdr c) (block-all env)))) c)
                                                c)) (cdr s))) s))
         ((named-let? s) ; its body is a procedure , that can be called again in the loop
          (rebuild (ordered append (list h (cadr s) (walk-bindings (caddr s) env))
                           (walk-body (cdddr s) (bind (symbols-of (caddr s)) (cdddr s) (bind (list (cadr s)) #f (block-all env))))) s))
         ((let-form? s)
          (let* ((names (map car (cadr s)))
                 (scope (append (if (eq? h 'let) '() (map cadr (cadr s))) (cddr s)))
                 (env2 (bind names scope env)))
            (rebuild (ordered append (list h (walk-bindings (cadr s) (if (eq? h 'let) env env2))) (walk-body (cddr s) env2)) s)))
         ((memq h locals) (rebuild (cons h (walk-body (cdr s) env)) s))
         ((memq h sequences) (rebuild (cons h (walk-body (cdr s) env)) s))
         ((eq? h 'if) (rebuild (cons h (walk-if (cdr s) env)) s))
         ((eq? h 'cond) (rebuild (cons h (each (lambda (c) (if (and (pair? c) (list? c)) (rebuild (walk-body c env) c) c)) (cdr s))) s))
         ((and (eq? h 'case) (pair? (cdr s)))
          (rebuild (ordered append (list h (walk (cadr s) env))
                           (each (lambda (c) (if (and (pair? c) (list? c)) (rebuild (cons (car c) (walk-body (cdr c) env)) c) c)) (cddr s))) s))
         ((and (eq? h 'for-each-in) (>= (length s) 3) (list? (cadr s)) (= 2 (length (cadr s))) (symbol? (car (cadr s))))
          (rebuild (ordered append (list h (rebuild (list (car (cadr s)) (walk (cadr (cadr s)) env)) (cadr s)))
                           (walk-body (cddr s) (bind (list (car (cadr s))) (cddr s) env))) s))
         ((or (memq h definition-operators) (memq h assignment-operators) (memq h slice-operators) (memq h '(define def set! return)))
          (rebuild (cons h (each (lambda (x) (walk x env)) (cdr s))) s))
         ((or (memq h other-binding-forms) (and (symbol? h) (racket-for? h)))
          (rebuild (cons h (walk-body (cdr s) (unknown env))) s))
         ((and (memq h binding-forms) (pair? (cdr s)))
          (rebuild (cons h (walk-body (cdr s) (bind (all-symbols (cadr s)) #f (block-all env)))) s))
         ;; unknown form : a call of procedure , or a form as with-handlers , guard , let/ec , let-values , parameterize ...
         ;; the variables of outside can not be translated in it , those of a lambda or of a let written in it can be
         (else (rebuild (if (symbol? h)
                            (cons h (walk-body (cdr s) (block-all env)))
                            (each (lambda (x) (walk x (block-all env))) s)) s)))))))

  (define (first-n l n) (if (= n 0) '() (cons (car l) (first-n (cdr l) (- n 1)))))
  (define (after-n l n) (if (= n 0) l (after-n (cdr l) (- n 1))))

  (define (walk-bindings bs env)
    (rebuild (each (lambda (b) (if (and (pair? b) (list? b) (= 2 (length b))) (rebuild (list (car b) (walk (cadr b) env)) b) b)) bs) bs))

  (define (walk-if l env) (walk-branches (without-markers l) env))
  (define (walk-branches l env) ; (if test a b) , (if test then a ... else b ...) , (if test (then a ...) (else b ...))
    (let loop ((l l) (env2 env))
      (cond ((null? l) '())
            ((memq (car l) '(then else)) (cons (car l) (loop (cdr l) env)))
            ((or (form? (car l) 'then) (form? (car l) 'else))
             (ordered cons (rebuild (cons (caar l) (walk-body (cdar l) env)) (car l)) (loop (cdr l) env)))
            (else (ordered cons (walk (car l) env2) (loop (cdr l) (bind (names-defined (car l) env2) (cdr l) env2)))))))

  ;; the statements of a body , in order : each definition is visible in the following ones ; gives as many statements
  (define (walk-body l env) (in-region (lambda () (walk-statements l env))))

  (define (walk-statements l env)
    (let loop ((rest l) (env env))
      (cond
        ((null? rest) '())
        ((marker? (car rest)) (set-region! (car rest)) (loop (cdr rest) env))
        (else
          (let ((names (names-defined (car rest) env)))
            (let ((first (walk (car rest) env))) ; before the rest : the markers act in order
              (cons first (loop (cdr rest) (bind names l env)))))))))

  (define (walk-toplevel l) ; the variables of the module are not translated
    (let ((env (let loop ((l l) (env '()))
                 (if (null? l) env (loop (cdr l) (bind (names-defined (car l) env) #f env))))))
      (in-region
       (lambda ()
         (let loop ((l l))
           (cond ((null? l) '())
                 ((marker? (car l)) (set-region! (car l)) (loop (cdr l)))
                 (else (let ((first (walk (car l) env))) (cons first (loop (cdr l)))))))))))


  ;; s : the loop ; kind : for , while or do (do ... while) ; init and update : only for for
  (define (translate s kind init test update body-read env0)
    (let* ((body (without-markers body-read)) ; a marker in the body of a loop has no effect
           (translate? (and annotated? on?))
           (new? (and init (pair? init) (= 3 (length init)) ; (for ((<+ k 0) ...) ...) : k is a variable of the loop only
                      (let ((names (names-defined init env0))) (and (pair? names) (null? (cdr names)) (not (assq #f env0)) #t))))
           (new? (or new? (and init (form? init '<+) (= 3 (length init)) (symbol? (cadr init)))
                     (and init (pair? init) (memq (car init) '(:+ ⥆)) (list? init) (= 3 (length init)) (symbol? (cadr init)))))
           (k (and new? (cadr init)))
           (after-init (append (list test) (if update (list update) '()) body))
           (env (cond (new? (bind (list k) after-init env0))
                      (init (bind (names-defined init env0) #f env0))
                      (else env0)))
           ;; the body is walked first : its inner loops are translated
           (init2 (and init (walk init env0)))
           (test2 (walk test env)) ; (in do ... while the test sees the definitions of the body , they are not modified in it)
           (update2 (and update (walk update env)))
           (body2 (walk-body body env))
           (statements (if update (append body (list update)) body))
           (statements2 (if update (append body2 (list update2)) body2))
           (body-names ; defined at each turn by the body
            (let loop ((l body) (env env) (names '()))
              (if (null? l) names
                  (let ((n (names-defined (car l) env))) (loop (cdr l) (bind n #f env) (append n names))))))
           (assigned (let loop ((l statements) (vs '())) ; in the order of the first assignments
                       (cond ((null? l) (reverse vs))
                             ((and (simple-assignment? (car l)) (not (memq (cadr (car l)) vs))) (loop (cdr l) (cons (cadr (car l)) vs)))
                             (else (loop (cdr l) vs)))))
           (candidate?
            (lambda (v)
              (let ((scope (scope-of v env)))
                (and scope
                     (not (memq v body-names))
                     (not (modifies? v test))
                     (every? (lambda (st) (if (and (simple-assignment? st) (eq? v (cadr st)))
                                              (not (modifies? v (caddr st)))
                                              (not (modifies? v st)))) statements)
                     (not (any? (lambda (x) (captured? v x macros)) scope))
                     (or (eq? v k) ; its name does not change
                         (not (any? (lambda (x) (rebinds? v x)) (cons test statements))))))))
           (args (if (or (not translate?) (occurs? 'break s) (occurs? 'continue s)
                         (and update (any? (lambda (v) (occurs? v update)) body-names))) ; the update does not see them
                     '()
                     (keep candidate? assigned))))
      (if (null? args)
          (rebuild (cond ((eq? kind 'for) (append (list 'for (rebuild (list init2 test2 update2) (cadr s))) body2))
                         ((eq? kind 'while) (append (list 'while test2) body2))
                         (else (append (list 'do) body2 (list 'while test2)))) s)
          (let* ((names (each (lambda (v) (if (eq? v k) k (fresh (symbol->string v)))) args)) ; the names in the loop
                 (renaming (map cons args names))
                 (loop-name (fresh "loop"))
                 (in (lambda (x) (rename x renaming)))
                 (call (cons loop-name names))
                 (exit (let ((out (keep (lambda (v) (not (eq? v k))) args)))
                         (map (lambda (v) (list 'set! v (cdr (assq v renaming)))) out)))
                 (with-test ; (if test next exit)
                  (lambda (next)
                    (cond ((null? exit) (list 'when (in test2) next))
                          ((null? (cdr exit)) (list 'if (in test2) next (car exit)))
                          (else (list 'if (in test2) next (cons 'begin exit))))))
                 (argument-assignment? (lambda (st) (and (simple-assignment? st) (assq (cadr st) renaming) #t))))
            ;; the statements of a turn , then the next turn ; gives a list of statements
            (define (turn l)
              (cond ((null? l) (if (eq? kind 'do) (list (with-test call)) (list call)))
                    ((and (not (eq? kind 'do)) (direct? l))
                     (list (cons loop-name
                                 (map (lambda (v) (let ((st (assigned-by v l))) (if st (in (caddr st)) (cdr (assq v renaming))))) args))))
                    ((argument-assignment? (car l))
                     (let group ((l l) (bindings '())) ; the following assignments in the same let*
                       (if (and (pair? l) (argument-assignment? (car l)) (not (and (pair? bindings) (not (eq? kind 'do)) (direct? l))))
                           (group (cdr l) (cons (relink (list (cdr (assq (cadr (car l)) renaming)) (in (caddr (car l)))) (car l)) bindings))
                           (list (append (list (if (null? (cdr bindings)) 'let 'let*) (reverse bindings)) (turn l))))))
                    (else (cons (in (car l)) (turn (cdr l))))))
            ;; are all the statements l assignments of arguments , independent and without effects ?
            (define (direct? l)
              (and (every? argument-assignment? l)
                   (every? (lambda (st) (pure? (caddr st))) l)
                   (let loop ((l l)) ; no expression uses a variable modified before it , no variable modified twice
                     (or (null? l)
                         (and (not (any? (lambda (st) (or (eq? (cadr st) (cadr (car l))) (occurs? (cadr (car l)) (caddr st)))) (cdr l)))
                              (loop (cdr l)))))))
            (define (assigned-by v l) (cond ((null? l) #f) ((eq? v (cadr (car l))) (car l)) (else (assigned-by v (cdr l)))))
            (define (block l) (if (null? (cdr l)) (car l) (append '(let ()) l)))
            (let* ((bindings (map (lambda (v n) (list n (if (eq? v k) (caddr init2) v))) args names))
                   (new-loop (append (list 'let loop-name bindings)
                                     (if (eq? kind 'do)
                                         (turn statements2)
                                         (list (with-test (block (turn statements2))))))))
              (relink (cond ((and init (not (memq k args))) (list 'let '() init2 new-loop)) ; the variable of init is not an argument
                            (else new-loop))
                      s))))))

  (define (except names renaming) (keep (lambda (p) (not (memq (car p) names))) renaming))
  (define (rename-except s names renaming) ; names are other variables in s
    (let ((inner (except names renaming))) (rebuild (map (lambda (x) (rename x inner)) s) s)))

  (define (rename s renaming)
    (cond ((symbol? s) (let ((r (assq s renaming))) (if r (cdr r) s)))
          ((not (pair? s)) s)
          ((eq? (car s) 'quote) s)
          ((and (eq? (car s) 'case) (list? s) (pair? (cdr s))) ; the data of case are not variables
           (rebuild (append (list 'case (rename (cadr s) renaming))
                            (map (lambda (c) (if (pair? c) (rebuild (cons (car c) (rename (cdr c) renaming)) c) c)) (cddr s))) s))
          ((and (memq (car s) lambdas) (list? s) (pair? (cdr s)) (any? (lambda (v) (assq v renaming)) (symbols-of (cadr s))))
           (rename-except s (symbols-of (cadr s)) renaming))
          ((and (proc-definition? s) (list? s) (any? (lambda (v) (assq v renaming)) (proc-formals s)))
           (rename-except s (proc-formals s) renaming))
          ((and (or (named-let? s) (and (let-form? s) (eq? (car s) 'let)))
                (any? (lambda (v) (assq v renaming)) (symbols-of (if (symbol? (cadr s)) (caddr s) (cadr s)))))
           (let* ((named (symbol? (cadr s)))
                  (bindings (if named (caddr s) (cadr s)))
                  (inner (except (symbols-of bindings) renaming)))
             (relink (append (if named (list 'let (cadr s)) (list 'let))
                             (list (map (lambda (b) (if (pair? b) (cons (car b) (rename (cdr b) renaming)) b)) bindings))
                             (map (lambda (x) (rename x inner)) (if named (cdddr s) (cddr s))))
                     s)))
          ((list? s) (rebuild (map (lambda (x) (rename x renaming)) s) s))
          (else (cons (rename (car s) renaming) (rename (cdr s) renaming)))))

  (define (clean s) ; removes the markers of the forms not visited by walk (the use of a macro ...) ; a quoted one is data
    (cond ((or (not (pair? s)) (memq (car s) '(quote quasiquote syntax quasisyntax quote-syntax))) s)
          ((marker? (car s)) (clean (cdr s)))
          (else (let ((first (clean (car s))) (rest (clean (cdr s))))
                  (if (and (eq? first (car s)) (eq? rest (cdr s))) s (relink (cons first rest) s))))))

  (clean
   (if (and (pair? code) (memq (car code) (cons module-begin '(module module*))))
       (walk code '())
       (walk code '((#f #f)))))) ; a form alone : the other variables of the program are not known
