;; This file is part of Scheme+

;; Copyright 2026 Damien MATTEI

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



;; The names of the types of Scheme+ (ℕ ℤ ℝ ℚ ℂ ℝ⁺ ℤ* ℕ*) and their predicates , used at run time (as values for the
;; predicates of the overloads chosen at run time : (overload-operator + (vec?) add-vec (vec? ℝ))).
;; The names of the types are macros that write the predicates (see ascii-alias.rkt).
;; In a module of their own , required and exported again by type.rkt : a program that uses them does not load the
;; infix parser (type.rkt requires it , and the parser does not run in RacketScript).

(module type-predicates racket/base

  (provide ℕ ℤ ℝ ℚ ℂ
	   ℝ⁺
	   ℤ* ℕ*
	   natural-fixnum?
	   nonzero-fixnum?
	   positive-fixnum?
	   nonnegative-flonum?)

  (require (only-in Scheme+/compat fixnum?) ; fixnum? (RacketScript has none , see compat.rkt)
	   Scheme+/ascii-alias) ;; the Unicode names are macros that write the ASCII names (portability)

  ;; reserved names of Scheme+ for the types : ℕ and ℤ are fixnum? (with the negative ones , bounded : not the sets of
  ;; mathematics) , ℝ is flonum? ; the annotation reads them as fixnum? and flonum? (annot+.rkt)

  ;; a natural number that is a fixnum : the type ℕ (an index of a vector or a string , without the negative indexes)
  (define (natural-fixnum? x)
    (and (fixnum? x) (>= x 0)))

  ;; a float that is not negative : the type ℝ⁺ , as Nonnegative-Flonum of Typed Racket it contains -0.0 and +nan.0
  ;; ((flsqrt -1.0) is +nan.0) ; sqrt , log , expt of a ℝ⁺ are floats (flsqrt , fllog , flexpt) , not complex numbers
  (define (nonnegative-flonum? x)
    (and (flonum? x) (not (< x 0.0))))

  ;; a fixnum that is not zero : the type ℤ* , a float to the power of a ℤ* is a float ((expt 2.0 0) is the exact 1)
  (define (nonzero-fixnum? x)
    (and (fixnum? x) (not (= x 0))))

  ;; a fixnum strictly positive : the type ℕ* , it is a ℕ and a ℤ*
  (define (positive-fixnum? x)
    (and (fixnum? x) (> x 0)))

  ;; the names of the types : macros that write the predicates
  (define-ascii-alias ℕ natural-fixnum?)
  (define-ascii-alias ℤ* nonzero-fixnum?)
  (define-ascii-alias ℕ* positive-fixnum?)
  (define-ascii-alias ℤ fixnum?)
  (define-ascii-alias ℝ flonum?)
  (define-ascii-alias ℝ⁺ nonnegative-flonum?)
  ;; only defined for now , not used by the annotation
  (define-ascii-alias ℚ rational?)
  (define-ascii-alias ℂ complex?)

  ) ; end module
