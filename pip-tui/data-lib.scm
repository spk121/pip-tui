(define-module (pip-tui data-lib)
  #:use-module (pip-tui typecheck)
  #:export (->pair
	    ->string
	    ->number
	    ->string/number))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; DATA LIB

;; Some conversion procedures that try harder than the regular
;; conversion procedures.

(define (->pair x)
  "Extracts the first two elements of vector-like or list-like object X as a pair.
If X is a thunk, evaluate it and try to extract a pair from the result."
  (define (two n)
    (check-range "->pair" (lambda (x) (>= n 2)) x "of at least two elements"))
  (cond
   [(and (pair? x) (not (list? x)))
    x]
   [(list? x)
    (two (length x))
    (cons (list-ref x 0) (list-ref x 1))]
   [(vector? x)
    (two (vector-length x))
    (cons (vector-ref x 0) (vector-ref x 1))]
   ;; SRFI-4 uniform vectors and bytevectors are handled by the
   ;; generic array? clause below.
   [(bitvector? x)
    (two (bitvector-length x))
    (cons (bitvector-ref x 0) (bitvector-ref x 1))]
   [(and (array? x) (= 1 (array-rank x)))
    (two (array-length x))
    (cons (array-ref x 0) (array-ref x 1))]
   [(procedure? x)
    (->pair (x))]
   [else
    (check-type "->pair" (const #f) x "list-like, with at least two elements")]))

(define (->string x)
  "Creates a string representation of X, which is a string, number,
boolean or a thunk that returns one of those types."
  (cond
   [(string? x)
    x]
   [(number? x)
    (number->string x)]
   [(procedure? x)
    (->string (x))]
   [(boolean? x)
    (if x "TRUE" "FALSE")]
   [else
    (format #f "~a" x)]))

(define (->number x)
  "Creates a numeric representation of X, which is a number, string,
boolean or is a thunk that returns one of those types."
  (cond
   [(number? x)
    x]
   [(string? x)
    (let ((n (string->number x)))
      (check-type "->number" (const n) x "a string of a number")
      n)]
   [(procedure? x)
    (->number (x))]
   [(boolean? x)
    (if x 1 0)]
   [else
    (check-type "->number" (const #f) x "a number, string or boolean")]))

(define (->string/number x)
  "Creates a pair containing a string and a number from the first two
elements of X, which is either a list-like variable or a thunk that
returns a list-like result."
  (cond
   [(procedure? x)
    (->string/number (x))]
   [else
    ((lambda (y)
       (cons
	(->string (car y))
	(->number (cdr y))))
     (->pair x))]))
     
