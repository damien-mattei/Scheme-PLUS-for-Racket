#lang scribble/manual

@title{infix-prefix-postfix reader for DrRacket}

@author[(author+email "Damien MATTEI" "Damien.MATTEI@univ-cotedazur.fr")]

@bold{Infix,prefix,postfix notation reader for DrRacket}

Install as a package.
 
Use:

#lang reader infix-prefix-postfix

or:

@defmodule[infix-prefix-postfix #:reader]{
This reader package provides the Infix,prefix,postfix notation reader/parser for DrRacket.

Source code: @url["https://gitlab.com/damien.mattei/infix-prefix-postfix"]

Package: @url["https://pkgs.racket-lang.org/package/infix-prefix-postfix"]
}


Designed to be used with Scheme+:

@defmodule[Scheme+]{
This package provides the Scheme+ language definitions.

Source code: @url["https://github.com/damien-mattei/Scheme-PLUS-for-Racket"]

Package: @url["https://pkgs.racket-lang.org/package/Scheme-PLUS-for-Racket"]
}


This is simply an alias of SRFI-105 Curly Infix for Racket Scheme.
