;;; Tests of the description and info menus in (pip-tui tui-list-menu).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-color-names)
             (pip-tui tui-widget)
             (pip-tui tui-list-menu))

(test-begin "tui-description-menu")

(define fg COLOR_INDEX_PIPGREEN1)
(define bg COLOR_INDEX_BLACK)

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Description menu

(with-test-screen (12 40)
  (let ([m (tui-description-menu-new
            0 0 5 24
            '(("Strength" . "5")
              ("Perception" "7" #:disabled #t)
              "Luck"
              ("Charisma" "3" #:data cha)))])
    (test-equal "keys in a column, values after it"
      '("Strength    5" "Perception  7" "Luck" "Charisma    3" "")
      (region 0 0 5 24))
    (test-equal "labels are the keys"
      '("Strength" "Perception" "Luck" "Charisma") (tui-list-menu-labels m))
    (test-equal "value of a pair" "5" (tui-list-menu-value m "Strength"))
    (test-equal "value in a list" "7" (tui-list-menu-value m 1))
    (test-equal "no value" #f (tui-list-menu-value m "Luck"))
    (test-equal "keywords after the value" '(#f cha)
      (list (tui-list-menu-enabled? m 1) (tui-list-menu-data m "Charisma")))
    (test-equal "the whole current line is reversed"
      (list (list bg fg) (list bg fg))
      (list (screen-colors 0 0) (screen-colors 0 12)))
    (tui-list-menu-set-value! m "Strength" "10")
    (test-equal "set-value!" "Strength    10" (car (region 0 0 1 24)))
    (take-symbolic-actions!)
    (press m #\newline)
    (test-equal "choosing reports the key"
      (list (list 'list-menu-select 0 "Strength" m))
      (take-symbolic-actions!))))

(with-test-screen (12 40)
  (let ([m (tui-description-menu-new
            0 0 3 20
            '(("A very long key" . "1") ("B" . "a value too wide to fit")))])
    (test-equal "the key column is at most half the menu, values cut off"
      '("A very lo…  1" "B           a value…")
      (region 0 0 2 20))
    (press m KEY_RIGHT)
    (test-equal "wide values scroll sideways"
      '("…y lo…  1" "…       a value too…")
      (region 0 0 2 20))
    (tui-description-menu-set-key-width! m 3)
    (press m KEY_LEFT)
    (test-equal "#:key-width"
      '("A …  1" "B    a value too wi…")
      (region 0 0 2 20))
    (tui-description-menu-set-column-gap! m 1)
    (test-equal "#:column-gap"
      '("A … 1" "B   a value too wid…")
      (region 0 0 2 20))))

(with-test-screen (12 40)
  (let ([m (tui-description-menu-new 0 0 2 12 '(("HP" . "345") ("AP" . "90"))
                                     #:value-alignment 'right)])
    (test-equal "right-aligned values"
      '("HP       345" "AP        90")
      (region 0 0 2 12))))

(with-test-screen (12 40)
  (let ([m (tui-description-menu-new 0 0 4 20 '(("b" . "2") ("c" . "3") ("a" . "1"))
                                     #:alphabetical? #t #:collation 'codepoint)])
    (test-equal "alphabetical by key" '("a  1" "b  2" "c  3")
      (take (region 0 0 4 20) 3))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Info menu

(define aid
  '(("Stimpak" . "Restores a small amount of health over time.")
    ("Rad-X" . "Raises radiation resistance.")
    ("Jet" . "")
    ("Mentats" . "Raises Intelligence and Perception for a while, at some risk of addiction.")
    ("Water" . "Wet.")))

(with-test-screen (16 40)
  (let ([m (tui-info-menu-new 0 0 14 28 aid)])
    (test-equal "long values word-wrap, so entries differ in height"
      '("Stimpak  Restores a small"
        "         amount of health"
        "         over time."
        "Rad-X    Raises radiation"
        "         resistance."
        "Jet"
        "Mentats  Raises Intelligence"
        "         and Perception for"
        "         a while, at some"
        "         risk of addiction."
        "Water    Wet."
        ""
        ""
        "")
      (region 0 0 14 28))
    (test-equal "every line of the current entry is reversed"
      (list (list bg fg) (list bg fg) (list fg bg))
      (map (lambda (y) (screen-colors y 12)) '(0 2 3)))
    (tui-list-menu-set-value! m "Jet" "Speeds you up.")
    (test-equal "set-value! re-wraps"
      '("Jet      Speeds you up." "Mentats  Raises Intelligence")
      (region 5 0 2 28))
    (tui-description-menu-set-wrap! m #f)
    (test-equal "turning off wrapping cuts values off instead"
      '("Stimpak  Restores a small a…" "Rad-X    Raises radiation r…" "Jet      Speeds you up.")
      (region 0 0 3 28))))

;; A short info menu, to scroll entries of different heights.
(with-test-screen (16 40)
  (let ([m (tui-info-menu-new 0 0 4 28 aid)])
    (test-equal "↓ when lines are hidden below"
      '("Stimpak  Restores a small"
        "         amount of health"
        "         over time."
        "Rad-X    Raises radiation  ↓")
      (region 0 0 4 28))
    (press m KEY_DOWN)
    (test-equal "scrolls only as far as needed to show the current entry"
      '("         amount of health  ↑"
        "         over time."
        "Rad-X    Raises radiation"
        "         resistance.       ↓")
      (region 0 0 4 28))
    (press m KEY_DOWN KEY_DOWN)
    (test-equal "an entry taller than the menu shows from its top"
      '("Mentats  Raises            ↑"
        "         Intelligence and"
        "         Perception for a"
        "         while, at some    ↓")
      (region 0 0 4 28))
    (press m KEY_DOWN)
    (test-equal "Down scrolls through a tall entry"
      '("         Intelligence and  ↑"
        "         Perception for a"
        "         while, at some"
        "         risk of addiction.↓")
      (region 0 0 4 28))
    (test-equal "without leaving it" "Mentats" (tui-list-menu-current-label m))
    (tui-list-menu-update-entries! m aid)
    (test-equal "updating with the same entries keeps the view"
      '("         Intelligence and  ↑"
        "         Perception for a"
        "         while, at some"
        "         risk of addiction.↓")
      (region 0 0 4 28))
    (press m KEY_DOWN)
    (test-equal "then moves on, with the top entry starting above the menu"
      '("         Perception for a  ↑"
        "         while, at some"
        "         risk of addiction."
        "Water    Wet.")
      (region 0 0 4 28))
    (test-equal "to the next entry" "Water" (tui-list-menu-current-label m))
    (press m KEY_UP)
    (test-equal "Up onto a tall entry shows it from its top"
      '("Mentats  Raises            ↑"
        "         Intelligence and"
        "         Perception for a"
        "         while, at some    ↓")
      (region 0 0 4 28))
    (test-equal "Up got there" "Mentats" (tui-list-menu-current-label m))
    (press m KEY_DOWN KEY_UP)
    (test-equal "Up scrolls back through a tall entry scrolled down"
      '("Mentats  Raises            ↑"
        "         Intelligence and"
        "         Perception for a"
        "         while, at some    ↓")
      (region 0 0 4 28))
    (test-equal "still on it" "Mentats" (tui-list-menu-current-label m))
    (press m KEY_HOME)
    (press m KEY_NPAGE)
    (test-equal "Page Down passes the entries that fit in a screenful"
      "Jet" (tui-list-menu-current-label m))
    (press m KEY_NPAGE)
    (test-equal "and at least one" "Mentats" (tui-list-menu-current-label m))
    (press m KEY_HOME)
    (take-symbolic-actions!)
    (click m 2 20)
    (test-equal "a click on a later line of an entry chooses it"
      '(focus-request list-menu-select)
      (map car (take-symbolic-actions!)))
    (test-equal "it was already current" "Stimpak" (tui-list-menu-current-label m))
    (click m 3 2)
    (test-equal "a click on the next entry chooses that one"
      "Rad-X" (tui-list-menu-current-label m))))

(test-end "tui-description-menu")
