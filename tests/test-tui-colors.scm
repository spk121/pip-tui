;;; Tests of the colour pairs of (pip-tui pip-colors).

(use-modules (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-colors))

(test-begin "tui-colors")

(with-test-screen (4 20)
  (let ([a (color-indices-get-color-pair-index 46 0)]
        [b (color-indices-get-color-pair-index 0 46)])
    (test-assert "a pair is made for each pair of colours" (not (= a b)))
    (test-eqv "and found again" a (color-indices-get-color-pair-index 46 0))
    (test-equal "with its colours" '(46 0) (pair-content a))))

(with-test-screen (4 20)
  ;; Use up every pair ncurses can make: 256 foregrounds on 128
  ;; backgrounds is one more than guile-ncurses allows.
  (do ([bg 0 (1+ bg)]) ((= bg 128))
    (do ([fg 0 (1+ fg)]) ((= fg 256))
      (color-indices-get-color-pair-index fg bg)))
  (let ([p (color-indices-get-color-pair-index 196 255)])
    (test-assert "when no more pairs can be made, one is still given" (positive? p))
    (test-equal "the one made whose colours are nearest" '(196 15) (pair-content p))
    (test-eqv "and given again" p (color-indices-get-color-pair-index 196 255))))

(test-end "tui-colors")
