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



;; The procedures of SRFI 43 , 69 and 25 , fixnum? and modulo , used by the square brackets , the assignment , the
;; overloading and % of Scheme+ (bracket-apply.rkt , assignment.rkt , array.rkt , overload.rkt , modulo.rkt).
;;
;; Racket : each name is the procedure of the SRFI itself (or fixnum? and modulo of racket/base) : nothing changes.
;;
;; RacketScript (racks , see racketscript-target.rkt) : these SRFI do not work with RacketScript (SRFI 43 requires
;; racket/contract , SRFI 69 uses modulo , missing in RacketScript , SRFI 25 overflows the stack of node) and fixnum?
;; and modulo are missing in RacketScript , so the same names are defined with racket/base :
;;   - vector-copy : with vector-copy! ;
;;   - the hash tables of SRFI 69 (used by overload.rkt for its own tables) : the hash tables of Racket ;
;;     hash-table? is #f : the square brackets on the hash tables of SRFI 69 are not available ;
;;   - array? is #f : the square brackets on the arrays of SRFI 25 are not available ;
;;   - fixnum? : an exact integer in the range of the fixnums of Racket CS (61 bits) ;
;;   - modulo : with remainder (the remainder has the sign of the dividend , the modulo the sign of the divisor :
;;     when the two signs differ and the remainder is not 0 , the modulo is the remainder plus the divisor ;
;;     17 = (-3) · (-5) + 2 : (remainder 17 -5) is 2 , 17 = (-4) · (-5) + (-3) : (modulo 17 -5) is 2 + (-5) = -3).
;;
;; The names are always defined here , in both cases : only the bodies change. racks takes the module that defines a
;; name from the files compiled by Racket (also for the names written by the macros of Scheme+ in the modules of the
;; user) , but it expands from its source each module it compiles to JavaScript : so the name must come from this
;; module in both cases , and the choice is made in its body.
;;
;; For a port to another Scheme (Guile , Kawa) : the SRFI themselves.

(module compat racket/base

  (provide vector-copy
	   make-hash-table hash-table? hash-table-ref hash-table-set! hash-table-exists? hash-table->alist
	   array? array-ref array-set!
	   fixnum?
	   modulo)

  (require Scheme+/racketscript-target
	   (prefix-in racket: (only-in racket/base fixnum? modulo)))

  (if-racketscript
   (begin) ; RacketScript : no SRFI
   (require (prefix-in srfi43: (only-in srfi/43 vector-copy))
	    (prefix-in srfi69: (only-in srfi/69 make-hash-table hash-table? hash-table-ref hash-table-set!
					hash-table-exists? hash-table->alist))
	    (prefix-in srfi25: (only-in srfi/25 array? array-ref array-set!))))


  (define vector-copy
    (if-racketscript
     (case-lambda
       ((v) (vector-copy v 0 (vector-length v)))
       ((v start) (vector-copy v start (vector-length v)))
       ((v start end) (let ((copy (make-vector (- end start))))
			(vector-copy! copy 0 v start end)
			copy)))
     srfi43:vector-copy))

  (define make-hash-table
    (if-racketscript
     (case-lambda
       (() (make-hash))
       ((same? . rest) (cond ((eq? same? eq?) (make-hasheq))
			     ((eq? same? eqv?) (make-hasheqv))
			     (else (make-hash)))))
     srfi69:make-hash-table))

  (define hash-table?
    (if-racketscript
     (λ (x) #f)
     srfi69:hash-table?))

  (define hash-table-ref
    (if-racketscript
     (case-lambda
       ((table key) (hash-ref table key (λ () (error 'hash-table-ref "no value for the key" key))))
       ((table key fail) (hash-ref table key fail))
       ((table key fail succeed) (succeed (hash-ref table key fail))))
     srfi69:hash-table-ref))

  (define hash-table-set!
    (if-racketscript
     (λ (table key value) (hash-set! table key value))
     srfi69:hash-table-set!))

  (define hash-table-exists?
    (if-racketscript
     (λ (table key) (hash-has-key? table key))
     srfi69:hash-table-exists?))

  (define hash-table->alist
    (if-racketscript
     (λ (table) (hash->list table))
     srfi69:hash-table->alist))

  (define array?
    (if-racketscript
     (λ (x) #f)
     srfi25:array?))

  (define array-ref
    (if-racketscript
     (λ (a . indexes) (error 'array-ref "the arrays of SRFI 25 are not available with RacketScript"))
     srfi25:array-ref))

  (define array-set!
    (if-racketscript
     (λ (a . indexes-and-value) (error 'array-set! "the arrays of SRFI 25 are not available with RacketScript"))
     srfi25:array-set!))

  (define fixnum?
    (if-racketscript
     (λ (x) (and (exact-integer? x)
		 (<= -1152921504606846976 x 1152921504606846975)))
     racket:fixnum?))

  (define modulo
    (if-racketscript
     (λ (dividend divisor)
       (let ((r (remainder dividend divisor)))
         (if (or (zero? r)
                 (eq? (negative? r) (negative? divisor))) ; the same sign
             r
             (+ r divisor))))
     racket:modulo))

  ) ; end module
