#lang reader SRFI-105
;; RacketScript test : an overloaded operator
(require Scheme+)
(overload-operator + string-append (string?))
(displayln "### start")
(displayln {"ab" + "cd"})
(displayln {2 + 3})
