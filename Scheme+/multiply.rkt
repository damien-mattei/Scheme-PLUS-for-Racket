(module multiply racket/base


  (provide · ; alt gr + Maj + 1 --> · on french keyboard 
	   ×) ; alt gr + ; 
	   ;; macros that write *

  (require Scheme+/ascii-alias) ;; the Unicode names are macros that write the ASCII names (portability)


  #;(define · *)
  #;(define × *)
  (define-ascii-alias · *)
  (define-ascii-alias × *)


) ; end library
