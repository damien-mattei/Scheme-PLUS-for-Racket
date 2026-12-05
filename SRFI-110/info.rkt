#lang info

;; the collection SRFI-110 (the package is described by the info.rkt of the parent directory)
(define compile-omit-paths '("src" "deprecated" "compiled" "bootstrapping"))
(define test-omit-paths '("src" "deprecated" "compiled" "bootstrapping"))
(define version "3.4")
(define scribblings '(("scribblings/SRFI-110.scrbl" () (parsing-library))))
