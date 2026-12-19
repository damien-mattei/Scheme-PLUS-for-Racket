#lang racket/base

;; test-loops.rkt : the tests of SRFI-105/loops.rkt (the loops for , while , do ... while of Scheme+ translated into loops
;; with arguments) :
;;   1. for some programs : translated or not as expected , and the same results ;
;;   2. random programs : the same result and the same trace before and after the translation.
;; racket test-loops.rkt [number of random programs] [seed]

(require SRFI-105/loops racket/list racket/pretty)

(define failures 0)
(define checks 0)
(define (check name ok? . info)
  (set! checks (+ checks 1))
  (unless ok?
    (set! failures (+ failures 1))
    (printf "FAILED : ~a\n" name)
    (for ([i info]) (pretty-write i))))

(define ns (make-base-empty-namespace))
(parameterize ([current-namespace ns])
  (namespace-require 'racket)
  (namespace-require 'Scheme+))

(define (occurs? x s) (cond [(pair? s) (or (occurs? x (car s)) (occurs? x (cdr s)))] [else (eq? x s)]))
(define (args-of s) ; the names of the arguments of the loops made by the translation , the outer loops first
  (cond [(and (pair? s) (eq? (car s) 'let) (pair? (cdr s)) (symbol? (cadr s)) (regexp-match? #rx"^\\$loop\\$" (symbol->string (cadr s))))
         (cons (sort (map (lambda (b) (string->symbol (regexp-replace* #rx"^\\$|\\$[0-9]*$" (symbol->string (car b)) ""))) (caddr s)) symbol<?)
               (args-of (cdddr s)))]
        [(pair? s) (append (args-of (car s)) (args-of (cdr s)))]
        [else '()]))

(define counter 0)
(define (evaluate form call) ; in a module , as a program
  (set! counter (+ counter 1))
  (define name (string->symbol (format "test~a" counter)))
  (parameterize ([current-namespace ns])
    (eval `(module ,name racket (require Scheme+) (provide result) (define (note! x) x) ,form
             (define result (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))]) ,call))))
    (dynamic-require `(quote ,name) 'result)))

;; form : a definition ; args : the arguments expected for each loop made by the translation ; call : an expression
(define (test name form args call expected)
  (define module-form (translate-loops `(module m racket ,form)))
  (define new (cadddr module-form))
  (check (format "~a (arguments)" name) (equal? (args-of new) args) (args-of new) new)
  (check (format "~a (before)" name) (equal? (evaluate form call) expected) (evaluate form call))
  (check (format "~a (after)" name) (equal? (evaluate new call) expected) (evaluate new call) new)
  (when (null? args) (check (format "~a (the same object)" name) (eq? new form))))

(test "while" '(define (f n) (<+ k 0) (<+ s 0) (while (< k n) (:= s (+ s k)) (:= k (+ k 1))) (list k s)) '((k s)) '(f 5) '(5 10))
(test "while , zero turn" '(define (f n) (<+ k 0) (while (< k n) (:= k (+ k 1))) k) '((k)) '(f 0) 0)
(test "do ... while : one turn at least" '(define (f n) (<+ k 0) (do (:= k (+ k 1)) while (< k n)) k) '((k)) '(f 0) 1)
(test "do ... while : the test sees a definition of the body"
      '(define (f n) (<+ k 0) (do (:= k (+ k 1)) (<+ go (< k n)) while go) k) '((k)) '(f 4) 4)
(test "for" '(define (f n) (<+ s 0) (for ((<+ k 0) (< k n) (:= k (+ k 1))) (:= s (+ s k))) s) '((k s)) '(f 5) 10)
(test "for , := defines k (Racket)" '(define (f n) (<+ s 0) (for ((:= k 0) (< k n) (:= k (+ k 1))) (:= s (+ s k))) s) '((k s)) '(f 5) 10)
(test "for , k exists : its value is kept" '(define (f n) (<+ k 7) (for ((:= k 0) (< k n) (:= k (+ k 1))) (void)) k) '((k)) '(f 5) 5)
(test "for , a new k hides the other" '(define (f n) (<+ k 7) (for ((<+ k 0) (< k n) (:= k (+ k 1))) (void)) k) '((k)) '(f 5) 7)
(test "<- , ← and set!" '(define (f n) (<+ a 0) (<+ b 0) (<+ k 0) (while (< k n) (<- a (+ a 1)) (← b (+ b 2)) (set! k (+ k 1))) (list a b k))
      '((a b k)) '(f 3) '(3 6 3))
(test "a parameter" '(define (f n) (<+ s 0) (while (> n 0) (:= s (+ s n)) (:= n (- n 1))) s) '((n s)) '(f 4) 10)
(test "return of def in the middle"
      '(def (f v x) (for ((<+ k 0) (< k (vector-length v)) (:= k (+ k 1))) (when (= (vector-ref v k) x) (return k))) -1)
      '((k)) '(list (f #(5 7 9) 9) (f #(5 7 9) 4)) '(2 -1))
(test "the order : b sees the new a" '(define (f n) (<+ a 0) (<+ b 0) (<+ k 0) (while (< k n) (:= a (+ a 1)) (:= b (+ b a)) (:= k (+ k 1))) (list a b))
      '((a b k)) '(f 3) '(3 6))
(test "two assignments of a" '(define (f n) (<+ a 1) (<+ k 0) (while (< k n) (:= a (* a 2)) (:= a (+ a 1)) (:= k (+ k 1))) a) '((a k)) '(f 3) 15)
(test "a statement between the assignments"
      '(define (f n) (<+ l (quote ())) (<+ a 0) (<+ k 0)
         (while (< k n) (:= a (+ a 1)) (<+ p (* a 10)) (:= l (cons p l)) (:= k (+ k 1))) l) '((a k l)) '(f 3) '(30 20 10))
(test "the order of the effects"
      '(define (f n) (<+ log (list)) (define (note x) (set! log (cons x log)) x) (<+ a 0) (<+ b 0)
         (while (< a n) (:= b (note (+ a 100))) (:= a (note (+ a 1)))) (list a b log)) '((a b)) '(f 2) '(2 101 (2 101 1 100)))
(test "assigned in a when : not an argument , the others are"
      '(define (f n) (<+ m 0) (<+ k 0) (while (< k n) (when (odd? k) (:= m k)) (:= k (+ k 1))) (list m k)) '((k)) '(f 6) '(5 6))
(test "nested loops" '(define (f n) (<+ s 0) (for ((<+ i 0) (< i n) (:= i (+ i 1))) (for ((<+ j 0) (< j i) (:= j (+ j 1))) (:= s (+ s j)))) s)
      '((i) (j s)) '(f 5) 10)
(test "nested loops , the inner sum is local"
      '(define (f n) (<+ t 0) (for ((<+ i 0) (< i n) (:= i (+ i 1))) (<+ s 0) (for ((<+ j 0) (< j i) (:= j (+ j 1))) (:= s (+ s j))) (:= t (+ t s))) t)
      '((i t) (j s)) '(f 5) 10)
(test "captured by a lambda of the loop"
      '(define (f n) (<+ l (quote ())) (<+ k 0) (while (< k n) (:= l (cons (lambda () k) l)) (:= k (+ k 1))) (map (lambda (g) (g)) l)) '((l)) '(f 3) '(3 3 3))
(test "captured by a procedure defined before , that modifies it"
      '(define (f n) (<+ k 0) (<+ t 0) (define (next!) (:= k (+ k 1))) (while (< k n) (next!) (:= t (+ t k))) t) '((t)) '(f 4) 10)
(test "a lambda with its own variable of the same name"
      '(define (f n) (<+ i 0) (<+ s 0) (while (< i n) (:= s (+ s (apply + (map (lambda (i) (* i i)) (list 1 2))))) (:= i (+ i 1))) s) '((i s)) '(f 3) 15)
(test "error caught in the same procedure"
      '(define (f n) (<+ k 0) (with-handlers ((exn:fail? (lambda (e) 0))) (while #t (:= k (+ k 1)) (when (= k n) (error "stop")))) k) '() '(f 5) 5)
(test "let/ec in the same procedure" '(define (f n) (<+ k 0) (let/ec out (while #t (:= k (+ k 1)) (when (= k n) (out 0)))) k) '() '(f 5) 5)
(test "call/cc in the same procedure"
      '(define (f n) (<+ k 0) (call/cc (lambda (out) (while #t (:= k (+ k 1)) (when (= k n) (out 0))))) k) '() '(f 5) 5)
(test "error caught in the caller" '(define (f n) (define (g) (<+ k 0) (while #t (:= k (+ k 1)) (when (= k n) (error "stop")))) (with-handlers ((exn:fail? (lambda (e) n))) (g)))
      '((k)) '(f 5) 5)
(test "break" '(define (f n) (<+ s 0) (for ((<+ k 0) (< k n) (:= k (+ k 1))) (when (= k 3) (break)) (:= s (+ s k))) s) '() '(f 9) 3)
(test "continue" '(define (f n) (<+ s 0) (for ((<+ k 0) (< k n) (:= k (+ k 1))) (when (= k 3) (continue)) (:= s (+ s k))) s) '() '(f 5) 7)
(test "break in an inner while" '(define (f n) (<+ s 0) (for ((<+ k 0) (< k 1) (:= k (+ k 1))) (while #t (:= s (+ s 1)) (when (= s n) (break)))) s) '() '(f 5) 5)
(test "variable of the module" '(define g 0) '() 'g 0)
(test "variable of the module , modified by the loop"
      '(begin (define g 0) (define (show) g) (define (f n) (<+ l (quote ())) (while (< g n) (:= l (cons (show) l)) (:= g (+ g 1))) l)) '((l)) '(f 3) '(2 1 0))
(test "a name of the data of case" '(define (f n) (<+ k 0) (<+ s 0) (while (< k n) (case (quote k) ((k) (set! s (+ s 1))) (else 0)) (:= k (+ k 1))) s) '((k)) '(f 3) 3)
(test "quote and quasiquote" '(define (f n) (<+ k 0) (<+ l 0) (while (< k n) (:= l (list (quote k) (quasiquote (k (unquote k))))) (:= k (+ k 1))) l)
      '((l)) '(f 3) '(k (k 2)))
(test "a macro of the file" '(begin (define-syntax-rule (later x) (lambda () x)) (define (f n) (<+ k 0) (<+ g 0) (while (< k n) (when (= k 0) (:= g (later k))) (:= k (+ k 1))) (g)))
      '() '(f 3) 3)
(test "walrus" '(define (f n) (<+ k 0) (<+ j 0) (while (< (:=> k (+ k 1)) n) (:= j (+ j 1))) (list k j)) '((j)) '(f 4) '(4 3))
(test "the body defines its own variable of the same name"
      '(define (f n) (<+ a 1) (<+ k 0) (<+ l (quote ())) (while (< k n) (<+ a 10) (:= a (+ a k)) (:= l (cons a l)) (:= k (+ k 1))) (list a l)) '((k l)) '(f 3) '(1 (12 11 10)))
(test "let with the same name" '(define (f n) (<+ k 0) (<+ s 0) (while (< k n) (let ((k (* k 10))) (note! k)) (let up ((k k)) (when (> k 0) (up (- k 1)))) (:= k (+ k 1))) (list k s))
      '((k)) '(begin (f 3)) '(3 0))
(test "chained assignment" '(define (f n) (<+ a 0) (<+ b 0) (<+ k 0) (while (< k n) (:= a b (+ k 1)) (:= k (+ k 1))) (list a b k)) '((k)) '(f 3) '(3 3 3))
(test "named let : its variables , not the outer ones"
      '(define (f n) (<+ s 0) (let up ((a 0)) (<+ k 0) (while (< k a) (:= s (+ s 1)) (:= k (+ k 1))) (when (< a n) (up (+ a 1)))) s) '((k)) '(f 3) 6)
(test "let" '(define (f n) (let ((k 0) (s 0)) (while (< k n) (:= s (+ s k)) (:= k (+ k 1))) s)) '((k s)) '(f 5) 10)
(test "do of R7RS" '(define (f n) (do ((i 0 (+ i 1)) (t 0)) ((= i n) t) (<+ k 0) (while (< k i) (:= t (+ t 1)) (:= k (+ k 1))))) '((k t)) '(f 4) 6)
(test "if with then and else" '(define (f n) (if (> n 0) then (<+ k 0) (while (< k n) (:= k (+ k 1))) k else -1)) '((k)) '(list (f 3) (f 0)) '(3 -1))
(test "a loop in a lambda of a call" '(define (f n) (map (lambda (m) (<+ k 0) (while (< k m) (:= k (+ k 1))) k) (list n 2))) '((k)) '(f 3) '(3 2))
(test "a method" '(begin (define c% (class object% (super-new) (field (i 0)) (define/public (show) i)
                                     (define/public (run n) (<+ l (quote ())) (:= i 0) (while (< i n) (:= l (cons (show) l)) (:= i (+ i 1))) l)))
                         (define (f n) (send (new c%) run n))) '((l)) '(f 3) '(2 1 0))
(test "the update uses a name that the body defines"
      '(define (f n) (<+ d 2) (<+ s 0) (for ((<+ k 0) (< k n) (:= k (+ k d))) (<+ d 100) (:= s (+ s d))) s) '() '(f 4) 200)
(test "default value of a parameter" '(define (f n (g (lambda () n))) (<+ l (quote ())) (while (> n 0) (:= l (cons (g) l)) (:= n (- n 1))) l) '((l)) '(f 3) '(1 2 3))
(test "names already used" '(define (f n) (<+ $loop$ 5) (<+ $k$ 1) (<+ k 0) (while (< k n) (:= k (+ k $k$))) (list k $loop$)) '((k)) '(f 3) '(3 5))

;; the other Schemes : (:= v e) never defines v
(let ((s '(module m l (define (f n) (for ((:= k 0) (< k n) (:= k (+ k 1))) (g k)))))) (check "assignment-defines? #f" (eq? s (translate-loops s #f))))
;; expressions with effects are computed in the order of the program , in a let* , not as arguments of the call (the order of the
;; arguments is not the same in all the Schemes)
(check "effects in a let*"
       (equal? (translate-loops '(define (f n) (<+ a 0) (<+ b 0) (while (< a n) (:= b (g b)) (:= a (h a)))))
               '(define (f n) (<+ a 0) (<+ b 0) (let $loop$ (($b$ b) ($a$ a)) (if (< $a$ n) (let* (($b$ (g $b$)) ($a$ (h $a$))) ($loop$ $b$ $a$)) (begin (set! b $b$) (set! a $a$))))))
       (translate-loops '(define (f n) (<+ a 0) (<+ b 0) (while (< a n) (:= b (g b)) (:= a (h a))))))
(let ((seen 0)) (translate-loops '(module m l (define (f n) (<+ k 0) (while (< k n) (:= k (+ k 1))))) #t (lambda (new old) (set! seen (+ seen 1)) new))
  (check "relink is called" (> seen 0)))


;; ---------------------------------------------------------------- random programs

(define arguments (current-command-line-arguments))
(define number (if (> (vector-length arguments) 0) (string->number (vector-ref arguments 0)) 300))
(define seed (if (> (vector-length arguments) 1) (string->number (vector-ref arguments 1)) (random 1000000)))
(random-seed seed)
(define (pick . l) (list-ref l (random (length l))))
(define-syntax-rule (one-of e ...) ((pick (lambda () e) ...)))
(define names '(a b c p q))

(define (expr d vs) ; an expression with the variables vs
  (define (v) (list-ref vs (random (length vs))))
  (if (= d 0)
      (one-of (v) (v) (random 5))
      (one-of (v) `(+ ,(expr (- d 1) vs) ,(expr (- d 1) vs)) `(- ,(expr (- d 1) vs) 1) `(note ,(expr (- d 1) vs))
              `(modulo ,(expr (- d 1) vs) 7) `(if ,(test-expr vs) ,(expr (- d 1) vs) ,(expr 0 vs)))))
(define (test-expr vs) (one-of `(< ,(expr 0 vs) ,(expr 0 vs)) `(odd? ,(expr 0 vs)) `(> ,(expr 1 vs) 2)))
(define (body n d vs loop?) ; n statements , with the definitions visible after them
  (let loop ((i n) (vs vs))
    (if (= i 0) '()
        (let ((s (statement d vs loop?)))
          (cons s (loop (- i 1) (if (eq? (car s) '<+) (cons (cadr s) vs) vs)))))))
(define (assignment vs) (list (pick ':= ':= '<- 'set!) (list-ref vs (random (length vs))) (expr 2 vs)))
(define (statement d vs loop?)
  (define (sub) (body (+ 1 (random 3)) (- d 1) vs loop?))
  (if (or (= d 0) (< (random) 0.45))
      (one-of (assignment vs) (assignment vs) (assignment vs) `(note ,(expr 1 vs)))
      (one-of `(when ,(test-expr vs) ,@(sub))
              `(when ,(test-expr vs) (return (list 'returned ,(expr 1 vs))))
              `(when ,(test-expr vs) (error "caught"))
              `(if ,(test-expr vs) ($+> ,@(sub)) ($+> ,@(sub)))
              `(while (and (tick) ,(test-expr vs)) ,@(sub2 d vs))
              `(do ,@(sub2 d vs) while (and (tick) ,(test-expr vs)))
              (let* ((k (pick 'k 'i 'a)) (vs2 (cons k vs)))
                `(for ((,(pick '<+ ':=) ,k 0) (and (tick) (< ,k ,(+ 1 (random 4)))) (:= ,k (+ ,k 1)))
                   ,@(body (+ 1 (random 4)) (- d 1) vs2 #t)
                   ,@(if (< (random) 0.15) `((when ,(test-expr vs2) (,(pick 'break 'continue)))) '())))
              `(let ((,(pick 'x 'a 'b) ,(expr 1 vs))) ,@(sub))
              `(with-handlers ((exn:fail? (lambda (e) (note -1)))) ,@(sub))
              `(with-handlers ((exn:fail? (lambda (e) (note -1)))) (while (tick) ,(assignment vs) ,(assignment vs) (when ,(test-expr vs) (error "caught"))))
              `(call/cc (lambda (out) (while (tick) ,(assignment vs) ,(assignment vs) (when ,(test-expr vs) (out 0)))))
              `(for-each (lambda (,(pick 'x 'a)) ,@(sub)) (list 1 2))
              `(set! keep (cons (lambda () ,(expr 1 vs)) keep)))))
;; the body of a loop : sometimes with a definition that hides a variable , at the beginning (defined by the other variables)
(define (sub2 d vs)
  (define name (pick 'a 'b 'r))
  (define others (remq* (list name) vs))
  (if (< (random) 0.3)
      (cons `(<+ ,name ,(expr 1 others)) (body (+ 1 (random 4)) (- d 1) (cons name others) #t))
      (body (+ 1 (random 4)) (- d 1) vs #t)))

(define (program)
  `(def (f a b c) (<+ p ,(random 4)) (<+ q ,(random 4)) ,@(body (+ 2 (random 4)) 3 '(a b c p q) #f) (list a b c p q)))

(define (run form) ; the result , the trace , the values seen by the procedures kept , or the error
  (evaluate `(begin (define trace '()) (define keep '()) (define ticks 0)
                    (define (note x) (set! trace (cons x trace)) x)
                    (define (tick) (set! ticks (+ ticks 1)) (when (> ticks 300) (raise 'too-long)) #t)
                    ,form)
            '(let ((r (with-handlers ((symbol? (lambda (x) x)) (exn:fail? (lambda (e) (exn-message e)))) (f 1 2 3))))
               (list r trace (with-handlers ((exn:fail? (lambda (e) 'error))) (map (lambda (g) (g)) keep))))))

;; ---------------------------------------------------------------- the pragmas LOOPS-ON , LOOPS-OFF and the regions

(define (loop-proc name . markers) ; a procedure with a loop that can be translated
  `(define (,name n) ,@markers (<+ k 0) (while (< k n) (:= k (+ k 1))) k))
(define (loops-of . options) ; the names of the procedures whose loop is translated ; the markers must be removed
  (define new (apply translate-loops options))
  (check "no marker left" (not (regexp-match? #rx"LOOPS-|annotation-o" (format "~s" new))) new)
  (for/list ([f (cdddr new)] #:when (regexp-match? #rx"loop[$]" (format "~s" f))) (car (cadr f))))
(define (check-regions name forms expected . options)
  (define result (apply loops-of `(module m racket ,@forms) options))
  (check name (equal? result expected) forms result expected result))

(check-regions "LOOPS-OFF" `(,(loop-proc 'f) LOOPS-OFF ,(loop-proc 'g)) '(f))
(check-regions "LOOPS-OFF then LOOPS-ON" `(LOOPS-OFF ,(loop-proc 'f) LOOPS-ON ,(loop-proc 'g)) '(g))
(check-regions "LOOPS-OFF in a procedure" `(,(loop-proc 'f 'LOOPS-OFF) ,(loop-proc 'g)) '(g))
(check-regions "LOOPS-ON in a procedure" `(LOOPS-OFF ,(loop-proc 'f 'LOOPS-ON) ,(loop-proc 'g)) '(f))
(check-regions "ANNOTATION-OFF" `(,(loop-proc 'f) ,annotation-off-region ,(loop-proc 'g)) '(f))
(check-regions "before ANNOTATION-ON" `(,(loop-proc 'f) ,annotation-on-region ,(loop-proc 'g)) '(g) #t (lambda (new old) new) #f)
(check-regions "LOOPS-OFF and ANNOTATION-ON" `(LOOPS-OFF ,annotation-on-region ,(loop-proc 'f)) '() #t (lambda (new old) new) #f)
(loops-of '(module m racket (define-syntax-rule (my-begin e ...) (begin e ...)) ; in the use of a macro of the file
             (define (f n) (my-begin LOOPS-OFF (display n)))))
(let ((quoted '(define (q) '(LOOPS-OFF 1))))
  (check "quoted LOOPS-OFF" (equal? (translate-loops quoted) quoted) quoted (translate-loops quoted) '() '()))

(define translated 0)
(define invalid 0)
(for ([i number])
  (define form (program))
  (define new (cadddr (translate-loops `(module m racket ,form))))
  (unless (eq? new form)
    (define before (with-handlers ([exn:fail? (lambda (e) 'invalid)]) (run form))) ; a random program can be refused by Racket
    (if (eq? before 'invalid)
        (set! invalid (+ invalid 1))
        (let ((after (with-handlers ([exn:fail? (lambda (e) (exn-message e))]) (run new))))
          (set! translated (+ translated 1))
          (check (format "random program ~a" i) (equal? before after) form new before after)))))

(printf "random programs : ~a , translated and compared : ~a , refused by Racket : ~a , seed ~a\n" number translated invalid seed)
(printf "~a checks , ~a failures\n" checks failures)
(exit (if (= failures 0) 0 1))
