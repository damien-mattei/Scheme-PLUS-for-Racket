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



;; Is the program compiled to JavaScript by RacketScript (racks) or by Racket ?
;;
;; The choice is made at the expansion of the macros : racks expands every module from its source with the expander of
;; Racket , so a macro of Scheme+ can write a code for RacketScript and another one for Racket.
;;
;; racketscript-target? (at phase 1 , for the macros) is true when :
;;   - the running program is named racks (its launcher runs : racket -N racks -l- racketscript/compiler/main.rkt) ;
;;   - or the environment variable SCHEME_PLUS_RACKETSCRIPT is 1 (when racks is run in another way , for example
;;     racket -l racketscript/compiler/main ...).
;;
;; (if-racketscript form-for-racketscript form-for-racket) : the form chosen at the expansion , in an expression or
;; at the level of the module.
;;
;; For a port to another Scheme (Guile , Kawa) : racketscript-target? is always false.

(module racketscript-target racket/base

  (provide (for-syntax racketscript-target?)
	   if-racketscript)

  (require (for-syntax racket/base))


  (begin-for-syntax

    (define (racketscript-target?)
      (or (equal? (getenv "SCHEME_PLUS_RACKETSCRIPT") "1")
	  (let-values ([(dir name must-be-dir?) (split-path (find-system-path 'run-file))])
	    (and (path? name)
		 (equal? (path->string name) "racks"))))))


  (define-syntax (if-racketscript stx)
    (syntax-case stx ()
      ((_ form-for-racketscript form-for-racket)
       (if (racketscript-target?)
	   #'form-for-racketscript
	   #'form-for-racket))))

  ) ; end module
