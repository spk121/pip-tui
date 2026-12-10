;;; Tests of (pip-tui tui-list-menu).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ice-9 i18n)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-color-names)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-list-menu))

(test-begin "tui-list-menu")

(define fg COLOR_INDEX_PIPGREEN1)
(define bg COLOR_INDEX_BLACK)
(define dis COLOR_INDEX_PIPGREEN5)

(define (syms)
  "The symbols of the symbolic actions queued since the last call."
  (map car (take-symbolic-actions!)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Entries and drawing

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 5 12
                              '("Syrette" ("Iodex" #:disabled #t) ("Joy" #:data joy))
                              #:border-type 'border-light)])
    (test-equal "drawn with a border"
      '("┌──────────┐"
        "│Syrette   │"
        "│Iodex     │"
        "│Joy       │"
        "└──────────┘")
      (screen-region 0 0 5 12))
    (test-equal "labels" '("Syrette" "Iodex" "Joy") (tui-list-menu-labels m))
    (test-equal "length" 3 (tui-list-menu-length m))
    (test-equal "cursor starts on the first entry" 0 (tui-list-menu-current m))
    (test-equal "current entry is reversed" (list bg fg) (screen-colors 1 1))
    (test-equal "disabled entry" (list dis bg) (screen-colors 2 1))
    (test-equal "enabled entry" (list fg bg) (screen-colors 3 1))
    (test-equal "data" 'joy (tui-list-menu-data m "Joy"))
    (test-equal "no data" #f (tui-list-menu-data m 0))
    (test-equal "enabled?" #t (tui-list-menu-enabled? m "Joy"))
    (test-equal "disabled?" #f (tui-list-menu-enabled? m "Iodex"))
    (test-equal "index by label" 2 (tui-list-menu-index m "Joy"))
    (test-equal "index, missing label" #f (tui-list-menu-index m "Frenzy"))
    (test-equal "index, out of range" #f (tui-list-menu-index m 3))
    (test-error "bad entry keyword" #t
      (tui-list-menu-append! m '("Frenzy" #:colour 1)))
    (test-error "removing a missing entry" #t
      (tui-list-menu-remove! m "Frenzy"))))

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 3 10 '())])
    (test-equal "empty menu has no cursor" #f (tui-list-menu-current m))
    (test-equal "empty menu: nothing to select" #f (tui-list-menu-select! m))
    (test-equal "empty menu ignores keys" #f (press m KEY_DOWN))
    (test-equal "empty menu: the wheel does nothing" '(#f #f)
      (list (begin (click m 0 0 BUTTON4_PRESSED) (tui-list-menu-current m))
            (begin (click m 0 0 BUTTON5_PRESSED) (tui-list-menu-current m))))
    (tui-list-menu-append! m "First")
    (test-equal "first entry added gets the cursor" 0 (tui-list-menu-current m))
    (test-equal "it is shown" '(0 0) (screen-find "First"))))

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 3 10 '(("x" #:disabled #t) ("y" #:disabled #t)))])
    (test-equal "all disabled: cursor on the first" 0 (tui-list-menu-current m))
    (test-equal "all disabled: nothing to select" #f (tui-list-menu-select! m))
    (tui-list-menu-enable! m "y")
    (test-equal "cursor moves to an entry that is enabled" 1 (tui-list-menu-current m))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Changing entries

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 6 10 '("one" "two" "three" "four"))])
    (tui-list-menu-set-current! m "three")
    (tui-list-menu-insert! m "zero" 0)
    (test-equal "insert before keeps the cursor on its entry"
      "three" (tui-list-menu-current-label m))
    (tui-list-menu-remove! m "one")
    (test-equal "remove before keeps the cursor on its entry"
      "three" (tui-list-menu-current-label m))
    (tui-list-menu-remove! m "three")
    (test-equal "removing the current entry moves to the next"
      "four" (tui-list-menu-current-label m))
    (tui-list-menu-disable! m "four")
    (test-equal "disabling the current entry moves to the nearest"
      "two" (tui-list-menu-current-label m))
    (tui-list-menu-append! m "five")
    (test-equal "append" '("zero" "two" "four" "five") (tui-list-menu-labels m))
    (test-equal "screen follows"
      '("zero" "two" "four" "five" "" "")
      (map string-trim-right (screen-region 0 0 6 10)))
    (tui-list-menu-set-entries! m '("a" "b"))
    (test-equal "set-entries!" '("a" "b") (tui-list-menu-labels m))
    (test-equal "set-entries! leaves no old lines"
      '("a" "b" "" "" "" "")
      (map string-trim-right (screen-region 0 0 6 10)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Updating the entries

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 4 10 '("a" "b" "c" "d" "e" "f" "g" "h"))])
    (tui-list-menu-set-current! m "f")
    (take-symbolic-actions!)
    (test-equal "scrolled to the cursor" '("c        ↑" "d" "e" "f        ↓")
      (map string-trim-right (screen-region 0 0 4 10)))
    (tui-list-menu-update-entries! m '("a" "b" "c" "d" "e" "f" "g" "h" "i"))
    (test-equal "update: the cursor stays on its entry" "f"
      (tui-list-menu-current-label m))
    (test-equal "update: the menu stays scrolled" '("c        ↑" "d" "e" "f        ↓")
      (map string-trim-right (screen-region 0 0 4 10)))
    (test-equal "update: nothing is sent when the current entry is the same"
      '() (syms))
    (tui-list-menu-update-entries! m '("0" "a" "b" "c" "d" "e" "f" "g"))
    (test-equal "update: the cursor follows its entry when it moves" "f"
      (tui-list-menu-current-label m))
    (test-equal "update: nothing is sent when the entry only moves" '() (syms))
    (tui-list-menu-update-entries! m '("0" "a" "b" "c" "d" "e" "g"))
    (test-equal "update: when the entry is gone, the cursor keeps its place"
      "g" (tui-list-menu-current-label m))
    (test-equal "update: and the change is sent" '(list-menu-change) (syms))
    (tui-list-menu-update-entries! m '("x"))
    (test-equal "update: a shorter list puts the cursor on its last entry"
      "x" (tui-list-menu-current-label m))
    (take-symbolic-actions!)
    (tui-list-menu-update-entries! m '())
    (test-equal "update: an empty list leaves no current entry" #f
      (tui-list-menu-current m))
    (tui-list-menu-update-entries! m '("y" "z"))
    (test-equal "update: an empty menu gets its cursor on the first entry"
      "y" (tui-list-menu-current-label m))))

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 4 10 '(("Alpha" #:data 1) ("Beta" #:data 2)))])
    (tui-list-menu-set-current! m 1)
    (take-symbolic-actions!)
    (tui-list-menu-update-entries! m '(("Gamma" #:data 2) ("Alpha" #:data 1)))
    (test-equal "update: entries are matched by their data" "Gamma"
      (tui-list-menu-current-label m))
    (test-equal "update: a new label for the current entry is sent"
      '(list-menu-change) (syms))))

(with-test-screen (12 30)
  (let ([m (tui-description-menu-new 0 0 4 20 '(("HP" . "90") ("AP" . "60")))])
    (take-symbolic-actions!)
    (tui-list-menu-update-entries! m '(("HP" . "95") ("AP" . "60")))
    (test-equal "update: a description menu's new values are shown"
      "95" (tui-list-menu-value m "HP"))
    (test-equal "update: a new value for the current entry is sent"
      '(list-menu-change) (syms))
    (tui-list-menu-update-entries! m '(("HP" . "95") ("AP" . "65")))
    (test-equal "update: a new value elsewhere is not" '() (syms))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Keys

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 5 10
                              '("a" ("b" #:disabled #t) "c" "d" ("e" #:disabled #t)))])
    (take-symbolic-actions!)
    (test-equal "Down is used" #t (press m KEY_DOWN))
    (test-equal "Down skips a disabled entry" 2 (tui-list-menu-current m))
    (test-equal "moving sends list-menu-change" '(list-menu-change) (syms))
    (press m KEY_DOWN KEY_DOWN)
    (test-equal "Down stops at the last enabled entry" 3 (tui-list-menu-current m))
    (test-equal "no change at the end, no event" '(list-menu-change) (syms))
    (press m KEY_HOME)
    (test-equal "Home" 0 (tui-list-menu-current m))
    (press m KEY_END)
    (test-equal "End goes to the last enabled entry" 3 (tui-list-menu-current m))
    (press m KEY_UP)
    (test-equal "Up" 2 (tui-list-menu-current m))
    (take-symbolic-actions!)
    (test-equal "Enter is used" #t (press m #\newline))
    (test-equal "Enter sends list-menu-select with index, label and menu"
      (list (list 'list-menu-select 2 "c" m))
      (take-symbolic-actions!))
    (test-equal "other keys are not used" #f (press m #\x))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Scrolling

(define items (map (lambda (i) (format #f "Item ~a" i)) (iota 10)))

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 4 12 items)])
    (test-equal "↓ marker when entries are hidden below"
      '("Item 0      " "Item 1      " "Item 2      " "Item 3     ↓")
      (screen-region 0 0 4 12))
    (press m KEY_DOWN KEY_DOWN KEY_DOWN KEY_DOWN)
    (test-equal "scrolls to keep the cursor shown, with both markers"
      '("Item 1     ↑" "Item 2      " "Item 3      " "Item 4     ↓")
      (screen-region 0 0 4 12))
    (press m KEY_END)
    (test-equal "at the end, only ↑"
      '("Item 6     ↑" "Item 7      " "Item 8      " "Item 9      ")
      (screen-region 0 0 4 12))
    (press m KEY_PPAGE)
    (test-equal "Page Up moves a screenful" 5 (tui-list-menu-current m))
    (press m KEY_NPAGE)
    (test-equal "Page Down" 9 (tui-list-menu-current m))
    (widget-resize! m 10 12)
    (test-equal "no markers when everything fits after a resize"
      '("Item 0" "Item 1" "Item 2" "Item 3" "Item 4"
        "Item 5" "Item 6" "Item 7" "Item 8" "Item 9")
      (map string-trim-right (screen-region 0 0 10 12)))))

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 3 10 '("short" "a rather long entry" "x"))])
    (test-equal "a wide entry ends with an ellipsis"
      '("short     " "a rather …" "x         ")
      (screen-region 0 0 3 10))
    (test-equal "Right is used" #t (press m KEY_RIGHT))
    ;; The ellipsis takes the first column, so "short" scrolled four
    ;; columns shows only the ellipsis.
    (test-equal "scrolled sideways"
      '("…         " "…her long…" "…         ")
      (screen-region 0 0 3 10))
    (press m KEY_RIGHT KEY_RIGHT KEY_RIGHT KEY_RIGHT)
    (test-equal "scrolling stops at the end of the widest entry"
      '("…         " "…ong entry" "…         ")
      (screen-region 0 0 3 10))
    (press m KEY_LEFT KEY_LEFT KEY_LEFT KEY_LEFT KEY_LEFT)
    (test-equal "Left scrolls back"
      '("short     " "a rather …" "x         ")
      (screen-region 0 0 3 10))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Mouse

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 2 3 6 12 '("a" ("b" #:disabled #t) "c")
                              #:border-type 'border-light)])
    (take-symbolic-actions!)
    (test-equal "click is used" #t (click m 5 5))
    (test-equal "click moves the cursor" 2 (tui-list-menu-current m))
    (test-equal "click chooses and asks for the focus"
      (list (cons 'focus-request m)
            (list 'list-menu-change 2 "c" m)
            (list 'list-menu-select 2 "c" m))
      (take-symbolic-actions!))
    (click m 4 5)
    (test-equal "click on a disabled entry does not move" 2 (tui-list-menu-current m))
    (test-equal "it only asks for the focus" '(focus-request) (syms))
    (click m 5 3)
    (test-equal "click on the border chooses nothing" '(focus-request) (syms))
    (test-equal "click outside the menu is not used" #f (click m 0 0))
    (click m 4 5 REPORT_MOUSE_POSITION)
    (test-equal "the pointer moving over the menu does not ask for the focus"
      '() (syms))
    (click m 4 5 BUTTON4_PRESSED)
    (test-equal "wheel up moves up past the disabled entry" 0 (tui-list-menu-current m))
    (click m 4 5 BUTTON5_PRESSED)
    (test-equal "wheel down" 2 (tui-list-menu-current m))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Focus

(with-test-screen (12 30)
  (let* ([m1 (tui-list-menu-new 0 0 3 10 '("a" "b")
                                #:unfocused-highlight-color COLOR_INDEX_PIPGREEN4)]
         [m2 (tui-list-menu-new 0 12 3 10 '("c" "d"))]
         [amap (action-map-new '())])
    (for-each (lambda (w)
                (action-map-add-action! amap (widget-action-handler) w)
                (action-map-add-focusable! amap w))
              (list m1 m2))
    (test-equal "focused menu highlight" (list bg fg) (screen-colors 0 0))
    (press amap KEY_DOWN)
    (test-equal "keys go to the focused menu" '(1 0)
      (list (tui-list-menu-current m1) (tui-list-menu-current m2)))
    (press amap #\tab)
    (test-equal "Tab moves the focus" m2 (action-map-get-focus amap))
    (test-equal "unfocused highlight colour"
      (list bg COLOR_INDEX_PIPGREEN4) (screen-colors 1 0))
    (tui-list-menu-set-unfocused-highlight-color! m1 #f)
    (test-equal "unfocused highlight colour can be reset" #f
      (tui-list-menu-unfocused-highlight-color m1))
    (test-equal "reset unfocused highlight uses text colour"
      (list bg fg) (screen-colors 1 0))
    (test-error "invalid unfocused highlight colour is refused" #t
      (tui-list-menu-set-unfocused-highlight-color! m1 256))
    (test-equal "invalid unfocused highlight colour is not kept" #f
      (tui-list-menu-unfocused-highlight-color m1))
    (press amap KEY_DOWN)
    (test-equal "keys now go to the other menu" '(1 1)
      (list (tui-list-menu-current m1) (tui-list-menu-current m2)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Alphabetical order

(define words '("banana" "Apple" "öl" "zebra" "olive" "apple"))

(with-test-screen (12 30)
  (let ([m (tui-alphabetical-list-menu-new 0 0 8 10 words
                                           #:collation 'codepoint)])
    (test-equal "the shorthand makes an alphabetical menu"
      #t (tui-list-menu-alphabetical? m))
    (test-equal "code point order"
      '("Apple" "apple" "banana" "olive" "zebra" "öl")
      (tui-list-menu-labels m))
    (test-equal "drawn in that order"
      '("Apple" "apple" "banana" "olive" "zebra" "öl" "" "")
      (map string-trim-right (screen-region 0 0 8 10)))
    (tui-list-menu-set-current! m "olive")
    (tui-list-menu-append! m "cherry")
    (test-equal "an added entry goes in its place"
      '("Apple" "apple" "banana" "cherry" "olive" "zebra" "öl")
      (tui-list-menu-labels m))
    (test-equal "the cursor stays on its entry" "olive"
      (tui-list-menu-current-label m))
    (tui-list-menu-insert! m "Zulu" 0)
    (test-equal "an index given to insert! is ignored"
      '("Apple" "Zulu" "apple" "banana" "cherry" "olive" "zebra" "öl")
      (tui-list-menu-labels m))
    (tui-list-menu-remove! m "banana")
    (test-equal "removing keeps the order"
      '("Apple" "Zulu" "apple" "cherry" "olive" "zebra" "öl")
      (tui-list-menu-labels m))
    (test-equal "the cursor still on its entry" "olive"
      (tui-list-menu-current-label m))))

(with-test-screen (12 30)
  (let ([m (tui-alphabetical-list-menu-new 0 0 5 10
                                           '(("b" #:data 1) "a" ("b" #:data 2))
                                           #:collation 'codepoint)])
    (tui-list-menu-append! m '("b" #:data 3))
    (test-equal "equal labels stay in the order they were added"
      '(#f 1 2 3)
      (map (lambda (i) (tui-list-menu-data m i)) (iota 4)))
    (tui-list-menu-insert! m '("b" #:data 4) 0)
    (test-equal "also when inserted at an index"
      '(#f 1 2 3 4)
      (map (lambda (i) (tui-list-menu-data m i)) (iota 5)))))

(with-test-screen (12 30)
  (let ([m (tui-list-menu-new 0 0 8 10 '("c" "a" "b") #:collation 'codepoint)])
    (test-equal "not alphabetical by default" '("c" "a" "b") (tui-list-menu-labels m))
    (tui-list-menu-set-current! m "b")
    (tui-list-menu-set-alphabetical! m #t)
    (test-equal "turning it on sorts" '("a" "b" "c") (tui-list-menu-labels m))
    (test-equal "and the cursor follows its entry" "b"
      (tui-list-menu-current-label m))
    (tui-list-menu-set-alphabetical! m #f)
    (tui-list-menu-insert! m "d" 0)
    (test-equal "turning it off keeps the order, and insert! takes an index"
      '("d" "a" "b" "c") (tui-list-menu-labels m))
    (test-error "a bad collation is refused" #t
      (tui-list-menu-set-collation! m 'klingon))
    (test-equal "and not kept" 'codepoint (tui-list-menu-collation m))
    (test-error "a missing locale is refused" #t
      (tui-list-menu-set-collation! m "xx_XX.UTF-8"))))

;; Swedish files ö after z; German files it with o.  These tests need
;; the sv_SE.UTF-8 and de_DE.UTF-8 locales, and are skipped without
;; them.
(define (have-locale? name)
  (false-if-exception (make-locale (list LC_COLLATE LC_CTYPE) name)))

(define (test-locale-order name expected)
  (with-test-screen (12 30)
    (unless (have-locale? name)
      (test-skip 2))
    (test-equal (string-append name " order by name") expected
      (false-if-exception
       (tui-list-menu-labels
        (tui-alphabetical-list-menu-new 0 0 8 10 words #:collation name))))
    (test-equal (string-append name " order by locale object") expected
      (false-if-exception
       (tui-list-menu-labels
        (tui-alphabetical-list-menu-new
         0 12 8 10 words
         #:collation (make-locale (list LC_COLLATE LC_CTYPE) name)))))))

(test-locale-order "sv_SE.UTF-8" '("apple" "Apple" "banana" "olive" "zebra" "öl"))
(test-locale-order "de_DE.UTF-8" '("apple" "Apple" "banana" "öl" "olive" "zebra"))

(with-test-screen (12 40)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [M (tui-list-menu-new 0 0 5 20 '("A" "B" "C"))])
    (test-eq "entry 1.0 is no entry" #f (tui-list-menu-index M 1.0))
    (test-equal "so removing it is out of range" 'out-of-range
      (key (lambda () (tui-list-menu-remove! M 1.0))))
    (test-equal "and the entries are kept" '("A" "B" "C") (tui-list-menu-labels M))
    (test-equal "an index to insert at is an integer" 'wrong-type-arg
      (key (lambda () (tui-list-menu-insert! M "D" 1.5))))
    (test-equal "the scroll step is positive" 'wrong-type-arg
      (key (lambda () (tui-list-menu-set-scroll-step! M 0))))
    (test-equal "the entries are a list" 'wrong-type-arg
      (key (lambda () (tui-list-menu-set-entries! M "ABC"))))))

(test-end "tui-list-menu")
