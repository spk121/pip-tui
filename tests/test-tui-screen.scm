;;; Tests of the test screen in (tests screen), drawing with a label.

(use-modules (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-color-names)
             (pip-tui tui-widget)
             (pip-tui tui-label))

(test-begin "tui-screen")

(define original-lines (getenv "LINES"))
(define original-columns (getenv "COLUMNS"))

(with-test-screen (10 30)
  (test-equal "screen size" '(10 30) (getmaxyx (stdscr)))
  (test-equal "LINES is unchanged while the screen is active"
    original-lines (getenv "LINES"))
  (test-equal "COLUMNS is unchanged while the screen is active"
    original-columns (getenv "COLUMNS"))
  (test-equal "screen setup leaves no resize event" #f (getch (stdscr)))
  (test-equal "blank screen" (make-list 10 "") (screen-lines))

  (let ([label (tui-label-new 2 3 3 12 #:text "Hello"
                              #:border-type 'border-light
                              #:text-color COLOR_INDEX_PIPGREEN1
                              #:bg-color COLOR_INDEX_BLACK)])
    (test-equal "label drawn in place"
      '("┌──────────┐"
        "│Hello     │"
        "└──────────┘")
      (screen-region 2 3 3 12))
    (test-equal "screen-line trims" "   │Hello     │" (screen-line 3))
    (test-equal "screen-find" '(3 4) (screen-find "Hello"))
    (test-equal "screen-find, missing" #f (screen-find "Goodbye"))
    (test-equal "colours" (list COLOR_INDEX_PIPGREEN1 COLOR_INDEX_BLACK)
      (screen-colors 3 4))

    (tui-label-set-text! label "Bye")
    (test-equal "redrawn after a change" '(3 4) (screen-find "Bye"))

    (widget-hide! label)
    (test-equal "hidden" #f (screen-find "Bye"))))

(with-test-screen (5 20)
  (let ([label (tui-label-new 1 0 1 10 #:text "世X")])
    (test-equal "screen-find gives the column, after wide characters"
      '(1 2) (screen-find "X"))))

;; A second screen starts blank, and the size can differ.
(with-test-screen (5 20)
  (test-equal "second screen size" '(5 20) (getmaxyx (stdscr)))
  (test-equal "second screen is blank" (make-list 5 "") (screen-lines)))

(test-equal "LINES remains unchanged" original-lines (getenv "LINES"))
(test-equal "COLUMNS remains unchanged" original-columns (getenv "COLUMNS"))

(test-end "tui-screen")
