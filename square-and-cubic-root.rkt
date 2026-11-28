(module square-and-cubic-root racket/base


  (provide  √ ∛ ; macros that write sqrt and cube-root
	    cube-root)

  (require Scheme+/ascii-alias) ;; the Unicode names are macros that write the ASCII names (portability)



  ;; (√ 2)
  ;; 1.4142135623730951
  #;(define √ sqrt)
  (define-ascii-alias √ sqrt)

  ;; (∛ 7)
  ;; 1.912931182772389
  #;(define ∛ (lambda (x) (expt x (/ 1 3))))
  (define (cube-root x) (expt x (/ 1 3)))
  (define-ascii-alias ∛ cube-root)

)
