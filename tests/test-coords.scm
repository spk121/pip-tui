(use-modules (srfi srfi-64) (pip-tui coords))

(test-begin "coords")

(define C (coords-new 1 2 3 4))

(test-assert "coords?" (coords? C))
(test-equal "start-y" 1 (coords-get-start-y C))
(test-equal "width" 4 (coords-get-width C))
(test-equal "coords-values" '(1 2 3 4)
  (call-with-values (lambda () (coords-values C)) list))
(test-equal "receive-coords" 10
  (receive-coords (y x h w) (coords-values C) (+ y x h w)))
(test-equal "coords-adjust" '(2 3 1 2)
  (call-with-values
      (lambda () (coords-values (coords-adjust C 1 1 -2 -2)))
    list))

(test-assert "zero area: zero width" (coords-zero-area? (coords-new 0 0 5 0)))
(test-assert "zero area: zero height" (coords-zero-area? (coords-new 0 0 0 5)))
(test-assert "nonzero area" (not (coords-zero-area? C)))

(test-error "a start is an exact integer" #t (coords-new 1.5 0 1 1))
(test-error "a size is not negative" #t (coords-new 0 0 -1 1))
(test-error "nor a number of another kind" #t (coords-new 0 0 1 'w))
(test-error "a setter checks too" #t (coords-set-width! C -3))
(test-error "a delta is an exact integer" #t (coords-adjust C 0 0 0.5 0))
(test-equal "an adjusted size that would be negative is 0" '(1 2 0 0)
  (call-with-values (lambda () (coords-values (coords-adjust C 0 0 -10 -10))) list))

(test-end "coords")
