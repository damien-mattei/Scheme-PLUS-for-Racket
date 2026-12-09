#lang info

;; the package Scheme-PLUS-for-Racket : its collections are the sub directories Scheme+ , SRFI-105 , SRFI-110 ,
;; curly-infix and infix-sweet (each one has its own info.rkt , for its documentation and its omitted paths)
(define pkg-name "Scheme-PLUS-for-Racket")
(define collection 'multi)
(define pkg-desc "Scheme+ for Racket , with the readers SRFI-105 (curly infix) and SRFI-110 (sweet-expressions) and the languages curly-infix and infix-sweet")
(define version "21.1.1")
(define pkg-authors '(mattei))
(define license 'LGPL-3.0-or-later)
(define deps '("base"
	       "srfi-lib"
	       #;"sci" ; flomat removed : sci requires libgfortran
	       "r6rs-lib"
	       "reprovide-lang-lib"
	       "try-catch"
	       "r7rs"
	       "compatibility-lib"
	       "rackunit-lib"))
(define build-deps '("scribble-lib" "racket-doc" "scribble-doc" "rackunit-lib"))
