#lang reader SRFI-105
;; RacketScript test : the operators with Unicode names (macros that write the ASCII names , see ascii-alias.rkt) ,
;; in a call , in infix and as a value
;; (the floats are compared , not displayed : node displays 3 where Racket displays 3.0 ; ℝ and ℚ are not tested :
;; the numbers of RacketScript do not distinguish 2 and 2.0 , 1/2 is a float ; fl≠ is not tested : fl= fails in
;; RacketScript with --scheme-numbers)
(require Scheme+)
(displayln "### start")
(displayln (list {3 ≤ 4} {3 ≤ 4 ≤ 5} {5 ≥ 4} (≤ 1 2) (map ≥ '(1 5) '(2 4)) (procedure? ≤)))
(displayln (list {2 · 3} {2 × 3} {2 · 3 + 1} (· 2 3 4) (apply × '(1 2 3)) (procedure? ·)))
(displayln (list (√ 16) {(√ 2) > 1.414} {(∛ 27) > 2.999} (map √ '(1 4 9)) (procedure? ∛)))
(displayln (list (∣ 12 3) (^ 12 10) (~ 5) (& 12 10) (map ~ '(0 1)) {12 ∣ 3} {12 ^ 10}))
(displayln (list (∣∣ #f #f 7) (∣∣ #f) (procedure? ∣∣)))
(displayln (list {3 ≠ 4} {3 ≠ 3} (≠ 1 2) (<> 1 1) (fx≠ 1 2) (map ≠ '(1 2) '(1 3))))
(displayln (list (ℕ 3) (ℕ -3) (ℤ -3) (ℕ* 3) (ℤ* 0) (procedure? ℕ) (map ℕ '(1 -1))))
