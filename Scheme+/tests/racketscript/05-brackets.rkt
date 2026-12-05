#lang reader SRFI-105
;; RacketScript test : square brackets on vectors and strings , negative indexes , slices , ← on a bracket
(require Scheme+)
(displayln "### start")
{v ⥆ (make-vector 4 0)}
{v[1] ← 5}
{v[2] ← v[1] * 2}
(displayln v)
(displayln {v[-1]})
{vec ⥆ (vector 0 1 2 3 4 5)}
(displayln {vec[1 : 4]})
(displayln {"hello"[-1]})
(displayln {"elephant"[2 : 5]})
