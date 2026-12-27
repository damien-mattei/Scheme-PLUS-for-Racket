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



;; (call/escape proc) : the escape of return , return-rec , break and continue , written by the macros of Scheme+.
;;
;; Racket : it is call/cc , the expansion is exactly (call/cc proc).
;;
;; RacketScript (racks , see racketscript-target.rkt) : RacketScript has no call/cc and no call/ec , so the escape is
;; made by an exception : call-with-escape calls proc with an escape procedure k ; (k v ...) raises an escape holding a
;; tag (one for each call of call-with-escape) and the values v ... ; the handler of the same call-with-escape catches
;; only its own tag and returns the values. So a return of an outer procedure called inside an inner one goes to the
;; outer procedure. The escape is not an exn : a with-handlers of the user on exn:fail? does not catch it.
;; (In Racket this way is about 11 times slower than call/cc , and the body is not in tail position : it is used
;; only for RacketScript.)
;;
;; For a port to another Scheme (Guile , Kawa) : call/escape is call/cc.

(module escape racket/base

  (provide call/escape
	   call-with-escape)

  (require (for-syntax racket/base)
	   Scheme+/racketscript-target)


  (struct escape (tag vals))

  (define (call-with-escape proc)
    (define tag (gensym 'escape))
    (with-handlers ([(λ (e) (and (escape? e)
				 (eq? (escape-tag e) tag)))
		     (λ (e) (apply values (escape-vals e)))])
      (proc (λ vals (raise (escape tag vals))))))


  (define-syntax (call/escape stx)
    (syntax-case stx ()
      ((_ proc)
       (if (racketscript-target?)
	   #'(call-with-escape proc)
	   #'(call/cc proc)))))

  ) ; end module
