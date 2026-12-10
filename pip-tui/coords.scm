(define-module (pip-tui coords)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (pip-tui typecheck)
  #:export (coords-new
	    coords?
	    coords-get-start-y
	    coords-get-start-x
	    coords-get-height
	    coords-get-width
	    coords-values
	    coords-set-start-y!
	    coords-set-start-x!
	    coords-set-height!
	    coords-set-width!
	    coords-adjust
	    window-relative-coords
	    window-absolute-coords
	    coords-zero-area?
	    receive-coords))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; COORDS

;; A struct that describes the size of a region on the screen.
;; start-y (integer): the line # of the top row of the region
;; start-x (integer): the column # of the left column of the region
;; height (integer): the number of rows in the region
;; width (integer): the number of columns in the region

;; 

(define-record-type <coords>
  (%coords-new start-y
	       start-x
	       height
	       width)
  coords?
  (start-y coords-get-start-y %coords-set-start-y!)
  (start-x coords-get-start-x %coords-set-start-x!)
  (height coords-get-height %coords-set-height!)
  (width coords-get-width %coords-set-width!))

(define (check-place who n)
  (check-type who exact-integer? n "an exact integer"))

(define (check-size who n)
  (check-place who n)
  (check-range who (lambda (n) (>= n 0)) n "a size, 0 or more"))

(define (coords-new start-y start-x height width)
  "Returns a <coords> of the region whose top-left corner is at row
START-Y and column START-X, of HEIGHT rows and WIDTH columns.  The
start is an exact integer, and the size one that is not negative."
  (check-place "coords-new" start-y)
  (check-place "coords-new" start-x)
  (check-size "coords-new" height)
  (check-size "coords-new" width)
  (%coords-new start-y start-x height width))

(define (coords-set-start-y! C y)
  (check-place "coords-set-start-y!" y)
  (%coords-set-start-y! C y))

(define (coords-set-start-x! C x)
  (check-place "coords-set-start-x!" x)
  (%coords-set-start-x! C x))

(define (coords-set-height! C h)
  (check-size "coords-set-height!" h)
  (%coords-set-height! C h))

(define (coords-set-width! C w)
  (check-size "coords-set-width!" w)
  (%coords-set-width! C w))

(define (coords-values C)
  "Returns as multiple values the elements of a <coords> type."
  (values (coords-get-start-y C)
	  (coords-get-start-x C)
	  (coords-get-height C)
	  (coords-get-width C)))

(define (coords-adjust C delta-start-y delta-start-x delta-height delta-width)
  "Returns a new <coords>, which is like <coords> C adjusted by
DELTA-START-Y, DELTA-START-X, DELTA-HEIGHT, DELTA-WIDTH, exact integers.
A size that would be negative is 0."
  (for-each (lambda (d) (check-place "coords-adjust" d))
            (list delta-start-y delta-start-x delta-height delta-width))
  (coords-new
   (+ (coords-get-start-y C) delta-start-y)
   (+ (coords-get-start-x C) delta-start-x)
   (max 0 (+ (coords-get-height C) delta-height))
   (max 0 (+ (coords-get-width C) delta-width))))

(define (window-relative-coords win)
  "Given an ncurses panel window WIN, this returns a COORDS struct
with the 0,0 as the top-left corner and dimensions of the panel."
  ;; (ncurses curses) is referenced lazily so that the pure coords
  ;; procedures can be used without guile-ncurses.
  (let ((yx ((@ (ncurses curses) getmaxyx) win)))
    (coords-new 0 0 (first yx) (second yx))))

(define (window-absolute-coords win)
  "Given an ncurses window WIN, this returns a COORDS struct with the
top-left corner and the dimensions of the panel."
  (let ((maxyx ((@ (ncurses curses) getmaxyx) win))
	(begyx ((@ (ncurses curses) getbegyx) win)))
    (coords-new (first begyx) (second begyx) (first maxyx) (second maxyx))))

(define (coords-zero-area? C)
  "Returns #t if the area of the region is zero, e.g.
if the width is zero, the height is zero, or both are zero."
  (or (zero? (coords-get-width C))
      (zero? (coords-get-height C))))

(define-syntax-rule (receive-coords vars vals . body)
  (call-with-values (lambda () vals)
    (lambda vars . body)))
