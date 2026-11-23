#lang info

(define pkg-name "SRFI-110-for-Racket")
(define collection "SRFI-110")
(define compile-omit-paths '("src" "deprecated" "compiled" "bootstrapping"))
(define test-omit-paths '("src" "deprecated" "compiled" "bootstrapping"))
(define pkg-desc "SRFI-110 Curly Infix,Neoteric and Sweet expressions for Racket and R6RS (autodetection)")
(define version "3.4")
(define pkg-authors '(mattei))
(define scribblings '(("scribblings/SRFI-110.scrbl" () (parsing-library))))
(define build-deps '("scribble-lib" "racket-doc" "scribble-doc"))
(define license 'LGPL-3.0-or-later)

(define deps
  '("base"
    "srfi-lib"
    "r6rs-lib"
    "Scheme-PLUS-for-Racket"
    "SRFI-105-for-Racket"
    "r7rs"
    "compatibility-lib"
    "rackunit-lib"))

