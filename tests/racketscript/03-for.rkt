#lang reader SRFI-105
;; RacketScript test : the for of Scheme+ , without and with break and continue
(require Scheme+)
(displayln "### start")
{s ⥆ 0}
(for ({i ⥆ 0} {i < 10} {i ← i + 1})
  {s ← s + i})
(displayln s) ; 45
{s ← 0}
(for ({i ⥆ 0} {i < 10} {i ← i + 1})
  (when {i = 5} (break))
  {s ← s + i})
(displayln s) ; 0+1+2+3+4 = 10
{s ← 0}
(for ({i ⥆ 0} {i < 10} {i ← i + 1})
  (when (even? i) (continue))
  {s ← s + i})
(displayln s) ; 1+3+5+7+9 = 25
