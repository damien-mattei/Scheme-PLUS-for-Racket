

(module not-equal racket/base


  (provide <>
	   ≠
	   fx≠   ; used by the type annotation parser (annot+.rkt of SRFI-105) when the arguments are fixnums
	   fl≠  ; or flonums
	   fx<> fl<>) ; ≠ , fx≠ , fl≠ : macros that write <> , fx<> , fl<>

  (require (only-in racket/fixnum fx=)
	   (only-in racket/flonum fl=)
	   Scheme+/ascii-alias) ;; the Unicode names are macros that write the ASCII names (portability)


;; not equal operator for numbers

;; scheme@(guile-user)> (<> 1 2)
;; #t
;; scheme@(guile-user)> {1 <> 2}
;; #t
;; scheme@(guile-user)> {1 <> 1}
;; #f


(define (<> x y)
  (not (= x y)))

#;(define (≠ x y)
  (not (= x y)))
(define-ascii-alias ≠ <>)

;; specialized versions of ≠ (and <>) for fixnums and flonums
#;(define (fx≠ x y)
  (not (fx= x y)))

#;(define (fl≠ x y)
  (not (fl= x y)))

(define (fx<> x y)
  (not (fx= x y)))

(define (fl<> x y)
  (not (fl= x y)))

(define-ascii-alias fx≠ fx<>)
(define-ascii-alias fl≠ fl<>)


) ; end library
