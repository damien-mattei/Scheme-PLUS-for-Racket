(require Scheme+
         (rename-in racketscript/interop ($> js-call))
         "mandelbrot+.rkt")
(⥆ page ($ 'document))
(⥆ canvas (js-call page (getElementById ($/str "mandelbrot"))))
(⥆ context (js-call canvas (getContext ($/str "2d"))))
(⥆ width ($ canvas 'width))
(⥆ height ($ canvas 'height))
(⥆ image (js-call context (createImageData width height)))
(⥆ pixels ($ image 'data))
(⥆ max-iterations 50)
(⥆ x-min -2.2)
(⥆ x-max 0.8)
(⥆ y-max (/ (/ (· (- x-max x-min) height) width) 2))
(⥆ start (js-call ($ 'Date) (now)))
(for
 ((⥆ row 0) (< row height) (← row (+ row 1)))
 (⥆ cy (- y-max (/ (· row 2 y-max) height)))
 (for
  ((⥆ column 0) (< column width) (← column (+ column 1)))
  (⥆ c (make-rectangular (+ x-min (/ (· column (- x-max x-min)) width)) cy))
  (⥆ n (mandelbrot-iterations-complex c max-iterations))
  (⥆ t (/ n max-iterations))
  (⥆ i (· 4 (+ (· row width) column)))
  ($/:= ($ pixels i) (exact-round (· (· (· 9 (- 1 t)) (** t 3)) 255)))
  ($/:=
   ($ pixels (+ i 1))
   (exact-round (· (· (· 15 (** (- 1 t) 2)) (** t 2)) 255)))
  ($/:= ($ pixels (+ i 2)) (exact-round (· (· (· 8.5 (** (- 1 t) 3)) t) 255)))
  ($/:= ($ pixels (+ i 3)) 255)))
(js-call context (putImageData image 0 0))
(⥆ elapsed (- (js-call ($ 'Date) (now)) start))
($/:=
 ($ (js-call page (getElementById ($/str "info"))) 'textContent)
 ($/str
  (string-append
   (number->string width)
   " × "
   (number->string height)
   " points , "
   (number->string max-iterations)
   " iterations at most , with complex numbers , computed in "
   (number->string elapsed)
   " ms")))
