#lang racket/base

;; Used by build.sh : copies a page of web/ and replaces each line <!-- source file.rkt --> with the source code of
;; file.rkt , colored with the lexer of DrRacket (syntax-color/racket-lexer) : the comments , the strings and
;; constants , the parentheses , the symbols.
;;
;; Usage : racket highlight.rkt web/page.html > site/page.html

;; Author: Damien Mattei

(require racket/string
         racket/file
         syntax-color/racket-lexer)

(define (escape text)
  (string-replace (string-replace (string-replace text "&" "&amp;") "<" "&lt;") ">" "&gt;"))

;; the class of a token : the same colors as DrRacket (see the CSS of the pages)
(define (class-of type)
  (case type
    ((comment sexp-comment) "comment")
    ((string constant) "constant")
    ((parenthesis) "parenthesis")
    ((symbol hash-colon-keyword) "symbol")
    ((other) "other")
    (else #f)))

;; the source code of a file as HTML : each token in a span of its class
(define (highlighted file)
  (define source (file->string file))
  (define in (open-input-string source))
  (port-count-lines! in)
  (define out (open-output-string))
  (let loop ()
    (define-values (text type paren start end) (racket-lexer in))
    (unless (eof-object? text)
      (define lexeme (escape (substring source (sub1 start) (sub1 end))))
      (define class (class-of type))
      (write-string (if class (string-append "<span class=\"" class "\">" lexeme "</span>") lexeme) out)
      (loop)))
  (get-output-string out))

(define page (vector-ref (current-command-line-arguments) 0))
(define directory (let-values ([(base name dir?) (split-path (path->complete-path page))]) base))

(for ([line (file->lines page)])
  (define source (regexp-match #px"^\\s*<!-- source (\\S+) -->\\s*$" line))
  (if source
      (let ([file (cadr source)])
        (printf "<h2 class=\"source-title\">~a</h2>\n<pre class=\"source\">~a</pre>\n"
                (escape file)
                (highlighted (build-path directory 'up file))))
      (displayln line)))
