#lang info

(define pkg-name "infix")
(define collection "infix")
(define compile-omit-paths '("doc" "deprecated" "compiled"))
(define test-omit-paths '("doc" "compiled" "bootstrapping"))
(define pkg-desc "infix alias for SRFI-105 Curly Infix for Racket")
(define version "1.0")
(define pkg-authors '(mattei))
(define scribblings '(("scribblings/infix.scrbl" () (parsing-library))))
(define build-deps '("scribble-lib" "racket-doc" "scribble-code-examples" "scribble-doc"))
(define license 'LGPL-3.0-or-later)

(define deps
  '("base"
    "SRFI-105-for-Racket"))
