#lang info

;; the collection Scheme+ (the package is described by the info.rkt of the parent directory)
(define compile-omit-paths '("deprecated" "library" "examples" "SRFI" "compiled" "src" "bootstrapping"))
(define test-omit-paths '("deprecated" "library" "examples" "SRFI" "compiled" "src" "bootstrapping"))
(define version "21.1.1")
(define scribblings '(("scribblings/Scheme-PLUS-for-Racket.scrbl" () (language))))
