#lang reader SRFI-105

;; The Mandelbrot set drawn with characters.

;; Author: Damien Mattei

;; In DrRacket : open this file and click Run (or in a terminal : racket mandelbrot-ascii+.rkt).
;;
;; In JavaScript , with RacketScript (raco pkg install racketscript , it needs Node.js) :
;;   racks -d js mandelbrot-ascii+.rkt
;;   node js/modules/mandelbrot-ascii+.rkt.js
;;
;; The drawing is the same in Racket and in Node.js. The drawing in a web page is mandelbrot-canvas+.rkt.

(require Scheme+
         "mandelbrot+.rkt")

{width ⥆ 72}
{height ⥆ 28}
{max-iterations ⥆ 60}

;; the rectangle of the complex plane
{x-min ⥆ -2.2}
{x-max ⥆ 0.8}
{y-min ⥆ -1.2}
{y-max ⥆ 1.2}

;; a character for each number of iterations , the last one for the points of the set
{characters ⥆ " .,:;-=+*#%@"}
{last ⥆ (string-length characters) - 1}

(for ({row ⥆ 0} {row < height} {row ← row + 1})
  {cy ⥆ y-max - row · (y-max - y-min) / (height - 1)}
  {line ⥆ ""}
  (for ({column ⥆ 0} {column < width} {column ← column + 1})
    {cx ⥆ x-min + column · (x-max - x-min) / (width - 1)}
    {n ⥆ (mandelbrot-iterations cx cy max-iterations)}
    {index ⥆ (last if (n = max-iterations) else (remainder n last))} ; (modulo is missing in RacketScript)
    {line ← (string-append line (string {characters[index]}))})
  (displayln line))
