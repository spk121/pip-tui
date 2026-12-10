;;; (pip-tui typecheck) -- checking the arguments of public procedures
;;;
;;; (check-type WHO PRED VAL WHAT) raises a wrong-type-arg error unless
;;; (PRED VAL), and (check-range WHO PRED VAL WHAT) an out-of-range one:
;;; WHO is the name of the procedure, a string, and WHAT says what VAL
;;; should have been, as "a string" or "from 0 to 7".  The older macros
;;; below raise the same error, but without the procedure's name.

(define-module (pip-tui typecheck)
  #:use-module (rnrs bytevectors)
  #:export (check-type
            check-range
            exact-non-negative-integer?
            exact-positive-integer?
            non-negative-real?
            typecheck
	    assert-bytevector
	    assert-exact-integer
	    assert-string
	    assert-symbol
	    ))

(define-syntax-rule (check-type who pred val what)
  (let ((v val))
    (unless (pred v)
      (scm-error 'wrong-type-arg who "Wrong type argument: ~S is not ~A"
                 (list v what) (list v)))))

(define-syntax-rule (check-range who pred val what)
  (let ((v val))
    (unless (pred v)
      (scm-error 'out-of-range who "Argument out of range: ~S is not ~A"
                 (list v what) (list v)))))

(define (exact-non-negative-integer? x)
  (and (exact-integer? x) (>= x 0)))

(define (exact-positive-integer? x)
  (and (exact-integer? x) (> x 0)))

(define (non-negative-real? x)
  "Whether X is a real number, not negative, and not NaN."
  (and (real? x) (>= x 0)))

;; Typecheck macros
(define-syntax typecheck
  (syntax-rules ()
    ((_ val type-name type-test)
     (check-type #f type-test val type-name))
    ((_ val type-name type-test1 type-test2)
     (check-type #f (lambda (x) (and (type-test1 x) (type-test2 x)))
                 val type-name))))

(define-syntax assert-bytevector
  (syntax-rules ()
    ((_ val)
     (typecheck val 'bytevector bytevector?))))

(define-syntax assert-exact-integer
  (syntax-rules ()
    ((_ val)
     (typecheck val 'exact-integer exact-integer?))))

(define-syntax assert-string
  (syntax-rules ()
    ((_ val)
     (typecheck val 'string string?))))

(define-syntax assert-symbol
  (syntax-rules ()
    ((_ val)
     (typecheck val 'symbol symbol?))))
