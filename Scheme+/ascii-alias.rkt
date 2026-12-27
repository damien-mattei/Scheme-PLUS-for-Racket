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



;; (define-ascii-alias unicode-name ascii-name) : unicode-name becomes a macro that writes ascii-name , in a call
;; ((≤ 2 3) is (<= 2 3)) and as a value ((map ≤ L) is (map <= L) , (procedure? ≤) is #t).
;;
;; The procedures of Scheme+ are defined and exported with ASCII names , the Unicode names (≤ , · , √ , ℝ ...) are
;; only written by the user. Not a variable : a variable exported with a Unicode name is a problem for some targets ,
;; as RacketScript , which gives the same JavaScript name to ≤ and ≥ (each unknown character becomes _).
;; (A rename transformer or (provide (rename-out [ascii-name unicode-name])) do not help : RacketScript keeps the
;; imported name.)
;;
;; For a port to another Scheme (Guile , Kawa) : (define unicode-name ascii-name).

(module ascii-alias racket/base

  (provide define-ascii-alias)

  (require (for-syntax racket/base))

  (define-syntax-rule (define-ascii-alias unicode-name ascii-name)
    (define-syntax (unicode-name stx)
      (syntax-case stx ()
	((_ . args) #'(ascii-name . args)) ; in a call
	(id (identifier? #'id) #'ascii-name)))) ; as a value

  ) ; end module
