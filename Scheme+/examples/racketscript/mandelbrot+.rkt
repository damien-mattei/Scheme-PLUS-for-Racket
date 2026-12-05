#lang reader SRFI-105

;; The Mandelbrot set : the number of iterations of z ← z ² + c before |z| > 2 , for a point c = cx + i·cy of the
;; complex plane. A module used by mandelbrot-ascii+.rkt (a drawing with characters , in DrRacket , Racket or
;; Node.js) and by mandelbrot-canvas+.rkt (a drawing in a canvas of a web page , with RacketScript).

;; Author: Damien Mattei

;; z = x + i·y : z ² + c = (x ² - y ² + cx) + i·(2·x·y + cy) , |z| > 2 when x ² + y ² > 4
;; (the squares are written x · x : the same floats in Racket and in JavaScript , then the same drawings)

(provide mandelbrot-iterations
         mandelbrot-iterations-complex)

(require Scheme+)


;; the number of iterations before |z| > 2 , or max-iterations when z stays in the disk (c is in the set)
;; (a while and not a return in a for : with RacketScript a return is made with an exception , slow when it is
;; done for each point , about 40 µs in Node.js)
(define (mandelbrot-iterations cx cy max-iterations)
  {x ⥆ 0.0}
  {y ⥆ 0.0}
  {n ⥆ 0}
  (while {(n < max-iterations) and (x · x + y · y ≤ 4.0)}
    {x-next ⥆ x · x - y · y + cx}
    {y ← 2.0 · x · y + cy}
    {x ← x-next}
    {n ← n + 1})
  n)


;; the same with complex numbers , as in mathematics : z ← z ² + c
;; (with RacketScript the complex numbers need the numbers of Scheme , --scheme-numbers , about 200 times slower than
;; the numbers of JavaScript ; in Racket this version is faster than the one with two reals)
(define (mandelbrot-iterations-complex c max-iterations)
  {z ⥆ 0}
  {n ⥆ 0}
  (while {(n < max-iterations) and ((magnitude z) ≤ 2)}
    {z ← z ² + c}
    {n ← n + 1})
  n)
