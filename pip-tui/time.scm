#!curly-infix

;;; Routines that deal with time and timing.

(define-module (pip-tui time)
  #:export (now
            current-clock))

(define (wall-clock)
  "Returns the time (in seconds) since 1970."
  (let ([t (gettimeofday)])
    {car(t) + {cdr(t) / 1000000.0}}))

;; The procedure that now calls.  Tests can parameterize it with a
;; clock they control.
(define current-clock (make-parameter wall-clock))

(define (now)
  "Returns the time (in seconds) since 1970, by the current clock."
  ((current-clock)))
