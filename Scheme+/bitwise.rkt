;; This file is part of Scheme+

;; Copyright 2024-2025 Damien MATTEI

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Lesser General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Lesser General Public License for more details.

;; You should have received a copy of the GNU Lesser General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


(module bitwise racket/base


  (provide << >>
	   & ∣ ^
	   ~) ; ∣ ^ ~ : macros that write bitwise-ior , bitwise-xor , bitwise-not

  (require Scheme+/ascii-alias) ;; the Unicode names are macros that write the ASCII names (portability)



(define (<< x n)
  (arithmetic-shift x n))

(define (>> x n)
  (arithmetic-shift x (- n)))

(define & bitwise-and)
#;(define ∣ bitwise-ior) ;; this is U+2223  because vertical line is reserved in Racket
#;(define ^ bitwise-xor)

#;(define ~ bitwise-not) 

(define-ascii-alias ∣ bitwise-ior) ;; this is U+2223  because vertical line is reserved in Racket
(define-ascii-alias ^ bitwise-xor) ; ^ and ~ are ASCII , but RacketScript gives them the same name as ∣
(define-ascii-alias ~ bitwise-not)

) ; end library

;; > {1 & 1 ^ 1 ∣ (~ 1)}
;; (∣ (^ (& 1 1) 1) (~ 1))
;; -2


;; > (~ 1)


;; (~ 1)
;; -2


;; > (bitwise-not 1)


;; (bitwise-not 1)
;; -2

