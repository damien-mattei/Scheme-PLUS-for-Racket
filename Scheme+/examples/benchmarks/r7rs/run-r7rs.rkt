#lang racket/base

;; run-r7rs.rkt : runs the R7RS benchmarks in Scheme (NAME.rkt) and in Scheme+ with the type annotation (NAME+.rkt) , each program
;; alone in its own racket , one after the other ; a table of the times in ms (the median of the rounds , each one the median of
;; 3 elapsed times) , the ratio Scheme / Scheme+ (greater than 1 : Scheme+ is faster) and its geometric mean , and the check that
;; the two versions give the same result.
;; Usage : raco make *.rkt ; racket run-r7rs.rkt [-r rounds] [name ...]   (default : 1 round , all the benchmarks)
;; To run on a machine at rest ; on a processor with performance and efficiency cores , on the performance cores
;; (taskset -c 0-11 racket run-r7rs.rkt , see lscpu -e).
;; Author: Damien Mattei

(require racket/cmdline racket/list racket/string racket/system racket/port racket/runtime-path racket/format)

(define-runtime-path here ".")
(define rounds 1)
(define names
  (command-line #:once-each [("-r") n "number of rounds" (set! rounds (string->number n))]
                #:args names
                (if (null? names)
                    '("fib" "tak" "nqueens" "primes" "quicksort" "puzzle" "mbrot" "pnpoly" "ray" "deriv" "fft" "gauss")
                    names)))

(define racket (find-executable-path (find-system-path 'exec-file)))

(define (run program) ; (time result)
  (define line (with-output-to-string (lambda () (system* racket (build-path here (string-append program ".rkt"))))))
  (define fields (string-split (string-trim line) " ; "))
  (unless (= (length fields) 4) (error 'run-r7rs "~a failed : ~a" program line))
  (list (string->number (third fields)) (fourth fields)))

(define (median l) (list-ref (sort l <) (quotient (length l) 2)))

(define runs (make-hash)) ; program -> its (time result)
(for* ([r rounds] [n names])
  (define both (list n (string-append n "+")))
  (for ([p (if (even? r) both (reverse both))]) ; the first one changes at each round
    (hash-update! runs p (lambda (l) (cons (run p) l)) '())))

(printf "~a ~a ~a ~a  same result\n" (~a "times in ms" #:width 12) (~a "Scheme" #:width 8 #:align 'right)
        (~a "Scheme+" #:width 8 #:align 'right) (~a "ratio" #:width 6 #:align 'right))
(define ratios
  (for/list ([n names])
    (define s (hash-ref runs n)) (define p (hash-ref runs (string-append n "+")))
    (define ts (median (map first s))) (define tp (median (map first p)))
    (define results (remove-duplicates (map second (append s p))))
    (define ratio (/ ts tp 1.0))
    (printf "~a ~a ~a ~a  ~a~a\n" (~a n #:width 12) (~a ts #:width 8 #:align 'right) (~a tp #:width 8 #:align 'right)
            (~a (~r ratio #:precision '(= 2)) #:width 6 #:align 'right)
            (if (null? (cdr results)) (car results) (format "DIFFERENT : ~a" results))
            (if (= rounds 1) "" (format "  Scheme ~a  Scheme+ ~a" (reverse (map first s)) (reverse (map first p)))))
    ratio))
(printf "geometric mean of the ratios : ~a\n" (~r (exp (/ (apply + (map log ratios)) (length ratios))) #:precision '(= 2)))
