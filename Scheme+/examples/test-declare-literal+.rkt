#lang reader SRFI-105

;; Test of declare-literal : (declare-literal op ...) tells the parser of Scheme+ to leave op as it is written , it is
;; no more an operator for it , because it belongs to the syntax of an other macro : the -> of _fun in the FFI of Racket.

;; Author: Damien Mattei

(module test-declare-literal racket

  (require (except-in Scheme+ ->) ; the -> of the FFI , that _fun recognizes by its binding
	   ffi/unsafe
	   (only-in racket/port with-output-to-string)
	   (only-in Scheme+/infix-with-precedence-to-prefix
		    use-pratt-parser?
		    !*prec-generic-infix-parser-prepare-runtime)
	   rackunit)

  (declare-literal ->) ; the parser of Scheme+ leaves the -> of _fun as it is written

  ;; 1. the FFI : the procedures of the C library , declared in { }
  {libc <+ (ffi-lib #f)}
  {getpid <+ (get-ffi-obj "getpid" libc (_fun -> _int))}
  {abs-c <+ (get-ffi-obj "abs" libc (_fun _int -> _int))}

  (check-true (> (getpid) 0))
  (check-equal? (abs-c -7) 7)


  ;; the reading of a whole file by the reader SRFI 105 (as for a file : the declarations of the parser are reset at the
  ;; beginning) , with the Pratt parser (by default) or with the original engine of Scheme+
  (define reader-read-syntax (dynamic-require 'SRFI-105 'read-syntax))

  (define (read-module text pratt?)
    (define result #f)
    (with-output-to-string ; the reader displays the code read
      (lambda ()
	(parameterize ((use-pratt-parser? pratt?))
	  (set! result (syntax->datum (reader-read-syntax "test.rkt" (open-input-string text)))))))
    result)

  ;; the last form of the module read : (module name racket form ... last)
  (define (last-form text pratt?)
    (last (read-module text pratt?)))

  ;; the same result with the two engines
  (define (check-reading text expected)
    (check-equal? (last-form text #t) expected)
    (check-equal? (last-form text #f) expected))

  (define with-literal "(module m racket (require Scheme+) (declare-literal ->) ")
  (define with-literals "(module m racket (require Scheme+) (declare-literal -> ×) ")
  (define without-literal "(module m racket (require Scheme+) ")


  ;; 2. a form between parenthesis with an operator in the middle : infix , except for a literal
  (check-reading (string-append without-literal "{x <+ (g -> h)})") '(<+ x (-> g h)))
  (check-reading (string-append with-literal "{x <+ (g -> h)})") '(<+ x (g -> h)))
  (check-reading (string-append with-literal "{f <+ (get-ffi-obj \"f\" lib (_fun -> _pointer))})")
		 '(<+ f (get-ffi-obj "f" lib (_fun -> _pointer))))
  ;; the first element is a procedure of the file : (f -> 5) is a call of f , not (-> f 5)
  (check-reading (string-append without-literal "(define (f x) x) {s <+ (f -> 5)})") '(<+ s (-> f 5)))
  (check-reading (string-append with-literal "(define (f x) x) {s <+ (f -> 5)})") '(<+ s (f -> 5)))

  ;; 3. a declared arithmetic operator is also a literal ; the other operators do not change
  (check-reading (string-append without-literal "{z <+ (a × b)})") '(<+ z (× a b)))
  (check-reading (string-append with-literals "{z <+ (a × b)})") '(<+ z (a × b)))
  (check-reading (string-append with-literals "{y <+ 3 * 4 + 1})") '(<+ y (+ (* 3 4) 1)))

  ;; 4. the simple rule of SRFI 105 stays : {a op b} is (op a b)
  (check-reading (string-append with-literal "{a -> b})") '(-> a b))

  ;; 5. a literal is like an unknown symbol : the expression is parsed at the execution , as {x <+ a foo b}
  (check-equal? (last-form (string-append with-literal "{x <+ a -> b})") #t)
		(let ((unknown (last-form (string-append without-literal "{x <+ a foo b})") #t)))
		  (list (first unknown)
			(list-set (second unknown) 4 '->) ; (list x <+ a foo b) --> (list x <+ a -> b)
			(third unknown))))

  ;; 6. the declaration acts only on the file where it is written : the next file read starts without literal
  (check-equal? (last-form (string-append with-literal "{x <+ (g -> h)})") #t) '(<+ x (g -> h)))
  (check-equal? (last-form (string-append without-literal "{x <+ (g -> h)})") #t) '(<+ x (-> g h)))

  ;; 7. with the type annotation
  (check-equal? (last-form (string-append with-literal "ANNOTATION-ON {x <+ (g -> h)})") #t) '(<+ x (g -> h)))

  ;; 8. the forms of Qi do not change
  (check-reading (string-append with-literal "{w <+ (f ~> g)})") '(<+ w (~> f g)))
  (check-reading (string-append with-literal "{v <+ (<< + 0)})") '(<+ v (<< + 0)))
  (check-reading (string-append with-literal "{u <+ (-< add1 sub1)})") '(<+ u (-< add1 sub1)))

  ;; 9. the parser of the execution (used by the REPL) : the macro declare-literal written at the top of this file has
  ;; given -> to it , so (g -> h) is parsed as (g foo h) , with the two engines ; the other operators do not change
  (define (parse-at-execution terms pratt?)
    (parameterize ((use-pratt-parser? pratt?))
      (!*prec-generic-infix-parser-prepare-runtime terms (lambda (op a b) (list op a b)))))

  (for-each (lambda (pratt?)
	      (define unknown (parse-at-execution '(g foo h) pratt?)) ; (... (list g foo h) ...)
	      (check-equal? (parse-at-execution '(g -> h) pratt?)
			    (list (first unknown)
				  (list-set (second unknown) 2 '->)
				  (third unknown)))
	      (check-equal? (parse-at-execution '(x := y + 1) pratt?) '(:= x (+ y 1))))
	    (list #t #f))

  (display "test-declare-literal : all the tests passed") (newline)

  ) ; end module
