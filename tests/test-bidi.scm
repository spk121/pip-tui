;;; Tests of (pip-tui fribidi) and the C procedures under it.

(use-modules (srfi srfi-64)
             (pip-tui fribidi))

(test-begin "bidi")

(test-equal "a Latin string is left to right" 'ltr (string-par-direction "hello"))
(test-equal "a Hebrew one right to left" 'rtl (string-par-direction "שלום"))
(test-equal "an empty string is ambiguous" 'on (string-par-direction ""))
(test-equal "reordered, a right-to-left string is reversed"
  "םולש" (string-logical->visual "שלום" 'rtl))
(test-equal "an empty string reorders to itself" "" (string-logical->visual "" 'ltr))

(let ((par-direction (@@ (pip-tui fribidi) %string-par-direction))
      (logical->visual (@@ (pip-tui fribidi) %string-logical->visual)))
  (test-error "%string-par-direction takes a string" #t (par-direction 42))
  (test-error "%string-logical->visual takes a string" #t (logical->visual 'x LTR))
  (test-error "and a paragraph direction" #t (logical->visual "abc" 12345)))

(test-equal "an unknown paragraph direction names string-logical->visual"
  '(wrong-type-arg "string-logical->visual")
  (catch #t (lambda () (string-logical->visual "abc" 'up))
    (lambda (key who . rest) (list key who))))

(test-end "bidi")
