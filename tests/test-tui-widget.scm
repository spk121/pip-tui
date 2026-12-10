;;; Tests of the widget base, (pip-tui tui-widget), drawn with labels.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-color-names)
             (pip-tui coords)
             (pip-tui event)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             (pip-tui tui-terminal))

(test-begin "tui-widget")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Borders

(define (border-of type)
  (with-test-screen (6 10)
    (let ([w (tui-label-new 0 0 3 4 #:border-type type)])
      (region 0 0 3 4))))

(test-equal "no border" '("" "" "") (border-of 'border-none))
(test-equal "light border" '("┌──┐" "│  │" "└──┘") (border-of 'border-light))
(test-equal "heavy border" '("┏━━┓" "┃  ┃" "┗━━┛") (border-of 'border-heavy))
(test-equal "rounded border" '("╭──╮" "│  │" "╰──╯") (border-of 'border-rounded))
(test-equal "double border" '("╔══╗" "║  ║" "╚══╝") (border-of 'border-double))

(with-test-screen (6 20)
  (let ([w (tui-label-new 0 0 3 6 #:text "ab")])
    (test-equal "the border can be changed later"
      '("┌────┐" "│ab  │" "└────┘")
      (begin (widget-set-border-type! w 'border-light) (region 0 0 3 6)))
    (test-equal "and taken away"
      '("ab" "" "")
      (begin (widget-set-border-type! w 'border-none) (region 0 0 3 6)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Padding, alignment and content coords

(with-test-screen (10 20)
  (let ([w (tui-label-new 0 0 5 10 #:text "ab" #:border-type 'border-light
                          #:horizontal-padding 2 #:vertical-padding 1)])
    (test-equal "padding inside the border"
      '("┌────────┐" "│        │" "│  ab    │" "│        │" "└────────┘")
      (region 0 0 5 10))
    (test-equal "content coords: (y x height width) inside border and padding"
      '(2 3 1 4) (call-with-values (lambda () (coords-values (widget-content-coords w))) list))
    (widget-set-horizontal-padding! w 0)
    (widget-set-vertical-padding! w 0)
    (test-equal "content coords without padding" '(1 1 3 8)
      (call-with-values (lambda () (coords-values (widget-content-coords w))) list))))

(with-test-screen (10 20)
  (let ([w (tui-label-new 0 0 3 8 #:text "ab"
                          #:horizontal-alignment 'right
                          #:vertical-alignment 'bottom)])
    (test-equal "right and bottom alignment" '("" "" "      ab")
      (region 0 0 3 8))
    (widget-set-horizontal-alignment! w 'center)
    (widget-set-vertical-alignment! w 'center)
    (test-equal "centred" '("" "   ab" "") (region 0 0 3 8))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Colours and attributes

(with-test-screen (10 20)
  (let ([w (tui-label-new 0 0 3 6 #:text "ab" #:border-type 'border-light
                          #:text-color COLOR_INDEX_PIPGREEN2
                          #:bg-color COLOR_INDEX_PIPGREEN5
                          #:border-color COLOR_INDEX_PIPGREEN4
                          #:attributes A_BOLD)])
    (test-equal "text colours"
      (list COLOR_INDEX_PIPGREEN2 COLOR_INDEX_PIPGREEN5) (screen-colors 1 1))
    (test-equal "background colour fills the empty cells"
      COLOR_INDEX_PIPGREEN5 (cadr (screen-colors 1 4)))
    (test-equal "border colour"
      (list COLOR_INDEX_PIPGREEN4 COLOR_INDEX_PIPGREEN5) (screen-colors 0 0))
    (test-assert "attributes" (logtest A_BOLD (screen-attributes 1 1)))
    (widget-set-text-color! w COLOR_INDEX_WHITE)
    (test-equal "changing a colour redraws"
      COLOR_INDEX_WHITE (car (screen-colors 1 1)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Focus

(with-test-screen (10 30)
  (let* ([a (tui-label-new 0 0 3 6 #:border-type 'border-light
                           #:border-color COLOR_INDEX_PIPGREEN4
                           #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1)]
         [b (tui-label-new 0 10 3 6 #:border-type 'border-light
                           #:border-color COLOR_INDEX_PIPGREEN4)]
         [amap (action-map-new '())])
    (for-each (lambda (w)
                (action-map-add-action! amap (widget-action-handler) w)
                (action-map-add-focusable! amap w))
              (list a b))
    (test-equal "the first focusable widget has the focus" '(#t #f)
      (list (widget-focused? a) (widget-focused? b)))
    (test-equal "a focused border uses focus-border-color"
      COLOR_INDEX_PIPLIGHTGREEN1 (car (screen-colors 0 0)))
    (press amap #\tab)
    (test-equal "Tab moves the focus" '(#f #t)
      (list (widget-focused? a) (widget-focused? b)))
    (test-equal "the border goes back to border-color"
      COLOR_INDEX_PIPGREEN4 (car (screen-colors 0 0)))
    (test-equal "without focus-border-color, focus keeps border-color"
      COLOR_INDEX_PIPGREEN4 (car (screen-colors 0 10)))))

(with-test-screen (10 30)
  (let* ([b (tui-terminal-new 0 0 2 10 "[Link]" #:draw-start-time 0)]
         [amap (action-map-new '())])
    (action-map-add-action! amap (widget-action-handler) b)
    (action-map-add-focusable! amap b)
    (widget-hide! b)
    (test-equal "a hidden widget gets no keys" #f (press amap #\newline))
    (test-equal "or clicks" #f (click amap 0 2))
    (widget-show! b)
    (test-equal "until it is shown again" #t (press amap #\newline))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Panels: show, hide, stacking, moving and resizing

(with-test-screen (10 30)
  (let ([a (tui-label-new 0 0 2 6 #:text "AAAAAA")]
        [b (tui-label-new 0 3 2 6 #:text "BBBBBB")])
    (test-equal "the newer widget is on top" "AAABBBBBB" (screen-line 0))
    (widget-top! a)
    (test-equal "widget-top!" "AAAAAABBB" (screen-line 0))
    (widget-bottom! a)
    (test-equal "widget-bottom!" "AAABBBBBB" (screen-line 0))
    (widget-hide! b)
    (test-equal "hidden" '(#t "AAAAAA") (list (widget-hidden? b) (screen-line 0)))
    (widget-show! b)
    (test-equal "shown again" '(#f "AAABBBBBB") (list (widget-hidden? b) (screen-line 0)))
    (widget-move! a 4 10)
    (test-equal "moved" '((4 10) "          AAAAAA")
      (list (widget-position a) (screen-line 4)))
    (widget-resize! a 1 3)
    (test-equal "resized" '((1 3) "          AAA" "")
      (list (widget-size a) (screen-line 4) (screen-line 5)))
    (widget-place! a 7 0 2 4)
    (test-equal "placed" '((7 0) (2 4) "AAAA")
      (list (widget-position a) (widget-size a) (screen-line 7)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Layout

(with-test-screen (10 20)
  (let ([w (tui-label-new 0 0 1 1 #:text "x"
                          #:layout (lambda (lines cols)
                                     (list (- lines 2) 0 2 cols)))])
    (test-equal "the layout sets the first position and size"
      '((8 0) (2 20)) (list (widget-position w) (widget-size w)))
    (resizeterm 15 30)
    (widget-handle-event w (resize-event-new #f))
    (test-equal "and is applied again on a resize event"
      '((13 0) (2 30)) (list (widget-position w) (widget-size w)))
    (test-equal "drawn in the new place" "x" (screen-line 13))
    (widget-set-layout! w (lambda (lines cols) (list 0 0 1 5)))
    (test-equal "widget-set-layout! applies it at once"
      '((0 0) (1 5)) (list (widget-position w) (widget-size w)))))

(with-test-screen (10 20)
  (let ([w (tui-label-new 1 2 3 4)])
    (resizeterm 15 30)
    (widget-handle-event w (resize-event-new #f))
    (test-equal "a widget without a layout stays put"
      '((1 2) (3 4)) (list (widget-position w) (widget-size w)))))

;; The border characters.
(test-assert "a border type has characters"
  ((@ (pip-tui border) border-top-left-char) 'border-light))
(test-error "an unknown border type is an error" #t
  ((@ (pip-tui border) border-top-left-char) 'border-dotted))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The drawing procedures of (pip-tui render-lib)

(with-test-screen (5 20)
  (let ([pan (newwin 5 20 0 0)]
        [key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [render-highlight (@ (pip-tui render-lib) render-highlight)]
        [render-bar (@ (pip-tui render-lib) render-bar)]
        [render-text (@ (pip-tui render-lib) render-text)]
        [render-padding (@ (pip-tui render-lib) render-padding)])
    (test-equal "render-highlight: false colours are the default" 'no-error
      (key (lambda ()
             (render-highlight pan 0 0 0 3 #:coords-list (coords-new 0 0 5 20)
                               #:hotspot-fg-color #f #:hotspot-bg-color #f))))
    (test-equal "render-bar: a bad vertical alignment, even one line high"
      'wrong-type-arg
      (key (lambda () (render-bar pan 0.5 #:coords-list (coords-new 0 0 1 10)
                                  #:valign 'middle))))
    (test-equal "render-bar: the ratio is a number" 'wrong-type-arg
      (key (lambda () (render-bar pan +nan.0 #:coords-list (coords-new 0 0 1 10)))))
    (test-equal "render-text: needs a coords list" 'wrong-type-arg
      (key (lambda () (render-text pan "hi"))))
    (test-equal "render-padding: the padding is not negative" 'wrong-type-arg
      (key (lambda () (render-padding #:coords-list (coords-new 0 0 5 20)
                                      #:hpad -1))))
    (delwin pan)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; A widget's size and properties are checked

(with-test-screen (10 30)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))])
    (test-equal "a widget of height 0 is out of range, not the whole screen"
      'out-of-range (key (lambda () (tui-label-new 0 0 0 5 #:text "x"))))
    (test-equal "nor is one at a negative column" 'out-of-range
      (key (lambda () (tui-label-new 0 -1 1 5 #:text "x"))))
    (test-equal "the size is an integer" 'wrong-type-arg
      (key (lambda () (tui-label-new 0 0 1.5 5 #:text "x"))))
    (test-equal "the vertical alignment is top, center or bottom" 'wrong-type-arg
      (key (lambda () (tui-label-new 0 0 1 5 #:vertical-alignment 'middle))))
    (test-equal "a colour is an index" 'wrong-type-arg
      (key (lambda () (tui-label-new 0 0 1 5 #:text-color 300))))
    (let ([w (tui-label-new 0 0 3 6 #:text "ab")])
      (test-equal "a setter checks its value" 'wrong-type-arg
        (key (lambda () (widget-set-horizontal-padding! w -1))))
      (test-equal "before it is set" 0 (widget-horizontal-padding w))
      (test-equal "a bad border type is not kept" 'wrong-type-arg
        (key (lambda () (widget-set-border-type! w 'border-wavy))))
      (test-equal "so the widget still draws" 'no-error
        (key (lambda () (widget-set-text-color! w COLOR_INDEX_WHITE))))
      (test-equal "a widget is not resized to a negative size" 'wrong-type-arg
        (key (lambda () (widget-resize! w -1 6))))
      (widget-resize! w 0 6)
      (test-equal "and resized to nothing, it is 1 high" '(1 6) (widget-size w))
      (widget-set-layout! w (lambda (lines cols) (list 0 0 (- lines 20) cols)))
      (test-equal "a layout too big for the screen gives a widget of height 1"
        '(1 30) (widget-size w))
      (widget-set-layout! w #f))))

(test-end "tui-widget")
