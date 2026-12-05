#lang reader SRFI-105
;; RacketScript test : infix expressions , precedence , superscripts , prefix inside infix , infix if
(require Scheme+)
(displayln "### start")
{x ⥆ 3}
(displayln {x ² + 2 * x + 1})
(define n 5)
(displayln {2 ⁿ⁻¹ + 1})
(displayln {3 * (- 9 4) + 2})
(displayln {(x > 2) and (x < 4)})
(displayln {"big" if (x > 10) else "small"})
