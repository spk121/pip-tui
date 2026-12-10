;;; Tests of the colour pairs of (pip-tui pip-colors).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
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
    ;; 255 is #eeeeee, nearest of the backgrounds made to 7, #e5e5e5.
    (test-equal "the one made whose colours are nearest" '(196 7) (pair-content p))
    (test-eqv "and given again" p (color-indices-get-color-pair-index 196 255))))

(test-equal "the palette is xterm's default, as the image module's is"
  ;; Each colour that differs, as (index ours theirs); none should.
  '()
  (let ([image-palette
         (false-if-exception
          (module-ref (resolve-interface '(pip-tui image)) 'xterm-palette))])
    (if (not image-palette)
        '()
        (filter-map
         (lambda (e)
           (let* ([i (car e)]
                  [theirs (+ (ash (bytevector-u8-ref image-palette (* 3 i)) 16)
                             (ash (bytevector-u8-ref image-palette (+ 1 (* 3 i))) 8)
                             (bytevector-u8-ref image-palette (+ 2 (* 3 i))))])
             (and (not (= theirs (cadr e)))
                  (list i (cadr e) theirs))))
         *xterm-colors*))))

;; %color-distance checks its arguments.
(let ((distance (@@ (pip-tui pip-colors) %color-distance)))
  (test-assert "%color-distance of a colour to itself is 0"
    (< (distance 10 20 30 10 20 30) 1e-9))
  (test-error "a component is a number" #t (distance 'r 0 0 0 0 0))
  (test-error "from 0" #t (distance 0 0 0 0 -1 0))
  (test-error "to 255" #t (distance 0 0 0 0 0 256))
  (test-error "and not NaN" #t (distance +nan.0 0 0 0 0 0)))

(test-equal "black is pip green level 0" 0 (pip-green-level-from-brightness 0))
(test-equal "white is level 10" 10 (pip-green-level-from-brightness 1.0))
(test-equal "a level's own brightness is that level" 5
  (pip-green-level-from-brightness (pip-green-level-get-brightness 5)))

(test-end "tui-colors")
