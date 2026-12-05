

(module modulo racket/base


  (provide % orig-%)

  (require (only-in Scheme+/compat modulo)) ; modulo of racket/base (or with remainder for RacketScript , which has none)


  (define % modulo)
  (define orig-% modulo)
  

) ;  end library
