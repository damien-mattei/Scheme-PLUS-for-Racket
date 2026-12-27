;; This file is part of Scheme+

;; Copyright 2023-2025 Damien MATTEI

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


(module disjunction racket/base


	(provide ∣∣ disjunction) ; ∣∣ : a macro that writes disjunction  ; this symbol is probably composed by other than | which is a reserved char in Racket, do not trust the apparence !

	(require Scheme+/ascii-alias) ;; the Unicode names are macros that write the ASCII names (portability)

	#;(define (∣∣ f . r) ; there exist many vertical pipe in the charset !
	     
	   (cond ((null? r) f)
		 (f #t)
		 (else
		  (apply ∣∣ r))))

	(define (disjunction f . r)
	   (cond ((null? r) f)
		 (f #t)
		 (else
		  (apply disjunction r))))

	(define-ascii-alias ∣∣ disjunction) ; there exist many vertical pipe in the charset !

) ;  end library
