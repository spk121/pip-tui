;;; Tests of (pip-tui tui-progress-bar).

(use-modules (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-color-names)
             (pip-tui tui-widget)
             (pip-tui tui-progress-bar))

(test-begin "tui-progress-bar")

(define (region y x h w)
  (screen-region y x h w))

(with-test-screen (10 30)
  (let ([b (tui-progress-bar-new 0 0 1 10)])
    (test-equal "empty bar" '("          ") (region 0 0 1 10))
    (tui-progress-bar-set-fraction! b 0.5)
    (test-equal "half full" '("█████     ") (region 0 0 1 10))
    (tui-progress-bar-set-fraction! b 1.0)
    (test-equal "full" '("██████████") (region 0 0 1 10))
    (tui-progress-bar-set-fraction! b 0.0625)
    (test-equal "eighths of a cell: 5/8" '("▋         ") (region 0 0 1 10))
    (tui-progress-bar-set-fraction! b 0.1375)
    (test-equal "a cell and three eighths" '("█▍        ") (region 0 0 1 10))
    (test-equal "fraction" 0.1375 (tui-progress-bar-fraction b))
    (test-equal "filled part colour"
      (list COLOR_INDEX_WHITE COLOR_INDEX_GREY37) (screen-colors 0 0))
    (test-equal "empty part colour"
      COLOR_INDEX_GREY37 (cadr (screen-colors 0 5)))
    (tui-progress-bar-set-bar-fg-color! b COLOR_INDEX_PIPGREEN1)
    (tui-progress-bar-set-bar-bg-color! b COLOR_INDEX_PIPGREEN5)
    (test-equal "bar colours can be changed"
      (list COLOR_INDEX_PIPGREEN1 COLOR_INDEX_PIPGREEN5) (screen-colors 0 0))))

(with-test-screen (10 30)
  (let ([b (tui-progress-bar-new 0 0 1 10)])
    (tui-progress-bar-set-fraction! b 1.5)
    (test-equal "a fraction above 1 draws a full bar" '("██████████")
      (region 0 0 1 10))
    (tui-progress-bar-set-fraction! b -0.5)
    (test-equal "a fraction below 0 draws an empty bar" '("          ")
      (region 0 0 1 10))))

(with-test-screen (10 30)
  (let ([b (tui-progress-bar-new 0 0 1 16 #:text "HP" #:fraction 0.5)])
    (test-equal "text to the left, then a gutter, then the bar"
      '("HP ██████▌      ") (region 0 0 1 16))
    (test-equal "text colour" (list COLOR_INDEX_WHITE COLOR_INDEX_BLACK)
      (screen-colors 0 0))
    (tui-progress-bar-set-text! b "LEVEL 48")
    (test-equal "changing the text shortens the bar"
      '("LEVEL 48 ███▌   ") (region 0 0 1 16))
    (tui-progress-bar-set-text-location! b 'top)
    (widget-resize! b 2 16)
    (test-equal "text above the bar"
      '("LEVEL 48        " "████████        ") (region 0 0 2 16))))

(with-test-screen (10 30)
  (let ([b (tui-progress-bar-new 0 0 3 12 #:text "AP" #:fraction 1.0
                                 #:border-type 'border-light)])
    (test-equal "inside a border"
      '("┌──────────┐" "│AP ███████│" "└──────────┘") (region 0 0 3 12))
    (test-equal "#:text-attributes is another name for #:attributes"
      #t
      (let ([c (tui-progress-bar-new 5 0 1 10 #:text "X"
                                     #:text-attributes A_BOLD)])
        (logtest A_BOLD (screen-attributes 5 0))))))

(with-test-screen (10 30)
  (test-equal "a bar with no room inside its border can be drawn" 'ok
    (catch #t
      (lambda ()
        (let ([b (tui-progress-bar-new 0 0 3 2 #:text "LEVEL"
                                       #:text-location 'left
                                       #:border-type 'border-light)])
          (tui-progress-bar-set-fraction! b 0.5)
          (screen-refresh!)
          'ok))
      (lambda (key . args) key))))

(with-test-screen (5 30)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [b (tui-progress-bar-new 0 0 1 10)])
    (test-equal "a fraction is a number" 'wrong-type-arg
      (key (lambda () (tui-progress-bar-set-fraction! b "half"))))
    (test-equal "and is kept" 0.0 (tui-progress-bar-fraction b))
    (test-equal "the text goes left or top" 'wrong-type-arg
      (key (lambda () (tui-progress-bar-set-text-location! b 'right))))))

(test-end "tui-progress-bar")
