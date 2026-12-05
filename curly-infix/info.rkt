#lang info

;; the collection curly-infix (the package is described by the info.rkt of the parent directory)
(define compile-omit-paths '("doc" "deprecated" "compiled"))
(define test-omit-paths '("doc" "compiled" "bootstrapping"))
(define scribblings '(("scribblings/curly-infix.scrbl" () (parsing-library))))
