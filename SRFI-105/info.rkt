#lang info

;; the collection SRFI-105 (the package is described by the info.rkt of the parent directory)
(define compile-omit-paths '("src" "deprecated" "compiled" "bootstrapping"))
(define test-omit-paths '("src" "deprecated" "compiled" "bootstrapping" "examples/annot-fuzz/run.rkt")) ; run.rkt : a long fuzzing , not a test
(define version "17.3")
(define scribblings '(("scribblings/SRFI-105.scrbl" () (parsing-library))))
