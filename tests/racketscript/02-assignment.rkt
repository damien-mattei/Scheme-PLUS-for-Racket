#lang reader SRFI-105
;; RacketScript test : the definition ⥆ and the assignment ←
(require Scheme+)
(displayln "### start")
{s ⥆ 0}
{s ← s + 3}
{s ← s * 2}
(displayln s)
{a ⥆ b ⥆ 7}
(displayln (list a b))
