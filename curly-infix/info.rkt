#lang info

(define pkg-name "curly-infix")
(define collection "curly-infix")
(define compile-omit-paths '("doc" "deprecated" "compiled"))
(define test-omit-paths '("doc" "compiled" "bootstrapping"))
(define pkg-desc "curly-infix alias for SRFI-105 Curly Infix for Racket")
(define version "1.0")
(define pkg-authors '(mattei))
(define scribblings '(("scribblings/curly-infix.scrbl" () (parsing-library))))
(define build-deps '("scribble-lib" "racket-doc" "scribble-doc" "Scheme-PLUS-for-Racket"))
(define license 'LGPL-3.0-or-later)

(define deps
  '("base"
    "SRFI-105-for-Racket"))
