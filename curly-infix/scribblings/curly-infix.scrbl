#lang scribble/manual

@title{curly-infix reader for DrRacket}

@author[(author+email "Damien MATTEI" "Damien.MATTEI@univ-cotedazur.fr")]

@bold{curly-infix notation reader for DrRacket}

Install as a package.
 
Use:

#lang reader curly-infix

or:

@defmodule[curly-infix #:reader]{
This reader package provides the curly-infix reader/parser for DrRacket.

Source code: @url["https://github.com/damien-mattei/Scheme-PLUS-for-Racket/tree/main/curly-infix"]

Package: @url["https://pkgs.racket-lang.org/package/Scheme-PLUS-for-Racket"] (the collection curly-infix)
}


Designed to be used with Scheme+:

@defmodule[Scheme+ #:no-declare #:link-target? #f]{
This package provides the Scheme+ language definitions.

Source code: @url["https://github.com/damien-mattei/Scheme-PLUS-for-Racket"]

Package: @url["https://pkgs.racket-lang.org/package/Scheme-PLUS-for-Racket"]
}


This is simply an alias of SRFI-105 Curly Infix for Racket Scheme: the collection SRFI-105 of the package @url["https://pkgs.racket-lang.org/package/Scheme-PLUS-for-Racket"]
