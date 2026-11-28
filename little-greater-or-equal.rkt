

(module little-greater-or-equal racket/base


  (provide ≤ ≥) ; macros that write <= and >=

  (require Scheme+/ascii-alias) ;; the Unicode names are macros that write the ASCII names (portability)


  ;; {3 ≤ 4}
  ;; #t

  ;; {3 ≤ 4 ≤ 5}
  ;; #t
  #;(define ≤ <=)
  (define-ascii-alias ≤ <=)

  #;(define ≥ >=)
  (define-ascii-alias ≥ >=)


) 
