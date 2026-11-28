#lang reader SRFI-105
;; RacketScript test : a procedure with a type annotation (the specialized operators of the floats)
(require Scheme+)
ANNOTATION-ON
(displayln "### start")
(define (σ z̃)
  (type ℝ z̃)
  {1.0 / (1.0 + (exp (- z̃)))})
(displayln (σ 2.0))
