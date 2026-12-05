#lang info

;; the collection infix-sweet (the package is described by the info.rkt of the parent directory)
(define compile-omit-paths '("doc" "deprecated" "compiled"))
(define test-omit-paths '("doc" "compiled" "bootstrapping"))
(define scribblings '(("scribblings/infix-sweet.scrbl" () (parsing-library))))
