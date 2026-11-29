#lang reader SRFI-105
;; RacketScript test : % and modulo (missing in RacketScript : defined with remainder in compat.rkt , exported by
;; Scheme+) with all the signs , and the slices with a step (they use modulo)
(require Scheme+)
(displayln "### start")
(displayln (list {17 % 5} {-17 % 5} {17 % -5} {-17 % -5} {0 % 5} {10 % 5}))
(displayln (list (modulo 17 -5) (modulo -17 5) (map modulo '(7 -7) '(3 3))))
{v ⥆ (vector 0 1 2 3 4 5 6 7)}
(displayln (list {v[1 : 7 : 2]} {v[: : 3]}))
