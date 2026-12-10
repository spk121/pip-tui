;;; Tests of (pip-tui tui-notebook).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             (pip-tui tui-button)
             (pip-tui tui-notebook))

(test-begin "tui-notebook")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

(define (move-mouse target y x)
  (click target y x REPORT_MOUSE_POSITION))

(define (changes)
  "The (INDEX LABEL) of each notebook-change action sent since last
time."
  (filter-map (lambda (a) (and (eq? (car a) 'notebook-change)
                               (list (cadr a) (caddr a))))
              (take-symbolic-actions!)))

(define labels '("Local Map" "World Map" "Quests" "Notes" "Radio"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(with-test-screen (4 66)
  (let ([nb (tui-notebook-new 1 0 3 66 labels)])
    (test-equal "at the bottom, the current tab's box straddles the line"
      '("   ┌───────────┐"
        "└──┤ Local Map ├── World Map ─── Quests ─── Notes ─── Radio ─────┘"
        "   └───────────┘")
      (region 1 0 3 66))
    (test-equal "the first page is current" 0 (tui-notebook-current nb))
    (take-symbolic-actions!)
    (define seen '())
    (define (note! i label book) (set! seen (cons (list i label (eq? book nb)) seen)))
    (add-hook! notebook-change-hook note!)
    (tui-notebook-set-current! nb 2)
    (test-equal "the box moves with the current page"
      '("                               ┌────────┐"
        "└─── Local Map ─── World Map ──┤ Quests ├── Notes ─── Radio ─────┘"
        "                               └────────┘")
      (region 1 0 3 66))
    (test-equal "and the change is sent" '((2 "Quests")) (changes))
    (test-equal "notebook-change-hook runs at once" '((2 "Quests" #t)) seen)
    (tui-notebook-set-current! nb 2)
    (test-equal "but not when the page stays the same" '() (changes))
    (test-equal "nor does the hook" 1 (length seen))
    (remove-hook! notebook-change-hook note!)
    (test-error "there is no page past the last" #t
      (tui-notebook-set-current! nb 5))))

(with-test-screen (4 66)
  (let ([nb (tui-notebook-new 0 0 3 66 labels #:tab-position 'top)])
    (test-equal "at the top, the labels sit on the line and the box opens onto it"
      '("   ┌───────────┐"
        "   │ Local Map │   World Map     Quests     Notes     Radio"
        "┌──┴───────────┴─────────────────────────────────────────────────┐")
      (region 0 0 3 66))))

(with-test-screen (4 66)
  (let* ([nb (tui-notebook-new 0 0 1 66 labels #:boxed? #f)]
         [fg (widget-text-color nb)]
         [bg (widget-bg-color nb)])
    (test-equal "without the box, the tab bar is one line"
      "└─── Local Map ─── World Map ─── Quests ─── Notes ─── Radio ─────┘"
      (car (region 0 0 1 66)))
    (test-equal "and the current label is in current-color"
      (list COLOR_INDEX_PIPLIGHTGREEN1 bg) (screen-colors 0 5))
    (test-assert "and bold" (logtest A_BOLD (screen-attributes 0 5)))
    (test-equal "the others are in the text colour" (list fg bg) (screen-colors 0 19))
    (tui-notebook-set-tab-position! nb 'top)
    (test-equal "at the top, the corners point down"
      "┌─── Local Map ─── World Map ─── Quests ─── Notes ─── Radio ─────┐"
      (car (region 0 0 1 66)))))

(with-test-screen (4 66)
  (let ([nb (tui-notebook-new 0 0 4 66 labels #:boxed? #f)])
    (test-equal "the tab bar goes at the bottom of a taller widget"
      '("" "" "" "└─── Local Map ─── World Map ─── Quests ─── Notes ─── Radio ─────┘")
      (region 0 0 4 66))))

(with-test-screen (4 28)
  (let ([nb (tui-notebook-new 0 0 1 28 labels #:boxed? #f)])
    (test-equal "labels that do not fit end with an ellipsis, before the corner"
      "└─── Local Map ─── World M…┘" (car (region 0 0 1 28)))
    (test-equal "a click on the corner chooses no tab" #f (click nb 0 27))
    (test-equal "but the cell before it does" #t (click nb 0 26))))

(with-test-screen (6 40)
  (let* ([below (tui-label-new 2 0 1 40 #:text "Below")]
         [nb (tui-notebook-new 1 0 1 40 '("One" "Two"))])
    (test-equal "a boxed tab bar too short for its box draws only what fits"
      '("" "   ┌─────┐" "Below") (region 0 0 3 40))))

(with-test-screen (4 40)
  (let ([nb (tui-notebook-new 0 0 3 40 '("One" "Two") #:line-color COLOR_INDEX_PIPGREEN4)])
    (test-equal "line-color colours the line" COLOR_INDEX_PIPGREEN4 (car (screen-colors 1 0)))
    (test-equal "and the box" COLOR_INDEX_PIPGREEN4 (car (screen-colors 0 3)))))

(with-test-screen (10 40)
  (let* ([width 40]
         [nb (tui-notebook-new 0 0 1 1 '("One" "Two")
                               #:layout (lambda (lines cols) (list (- lines 3) 0 3 width)))])
    (widget-hide! nb)
    (set! width 30)
    (widget-handle-event nb (resize-event-new '()))
    (test-equal "a hidden notebook still follows its layout" '((7 0) (3 30))
      (list (widget-position nb) (widget-size nb)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Pages

(with-test-screen (10 40)
  (let* ([a (tui-label-new 0 0 1 20 #:text "Page A")]
         [a2 (tui-label-new 1 0 1 20 #:text "More A")]
         [b (tui-label-new 0 0 1 20 #:text "Page B")]
         [nb (tui-notebook-new 7 0 3 40 (list (list "A" a a2) (list "B" b) "Empty"))])
    (test-equal "only the first page's widgets show" '("Page A" "More A")
      (region 0 0 2 20))
    (test-assert "the others are hidden" (widget-hidden? b))
    (test-equal "page widgets" (list a a2) (tui-notebook-page-widgets nb 0))
    (test-equal "labels" '("A" "B" "Empty") (tui-notebook-labels nb))
    (tui-notebook-set-current! nb 1)
    (test-equal "changing the page swaps the widgets" '("Page B" "") (region 0 0 2 20))
    (test-assert "and hides the old ones" (and (widget-hidden? a) (widget-hidden? a2)))
    (tui-notebook-set-current! nb 2)
    (test-equal "a page can have no widgets" '("" "") (region 0 0 2 20))
    (let ([c (tui-label-new 0 0 1 20 #:text "Page C")])
      (tui-notebook-add-page! nb "C" (list c))
      (test-equal "a page can be added" 4 (tui-notebook-length nb))
      (test-assert "its widgets are hidden" (widget-hidden? c))
      (tui-notebook-set-current! nb 3)
      (test-equal "until it is shown" "Page C" (car (region 0 0 1 20))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Keys and mouse

(with-test-screen (4 66)
  (let* ([nb (tui-notebook-new 1 0 3 66 labels)]
         [fg (widget-text-color nb)]
         [bg (widget-bg-color nb)])
    (take-symbolic-actions!)
    (test-equal "Right is used" #t (press nb KEY_RIGHT))
    (test-equal "and shows the next page" '((1 "World Map")) (changes))
    (press nb KEY_LEFT KEY_LEFT)
    (test-equal "Left wraps around to the last page" 4 (tui-notebook-current nb))
    (press nb KEY_RIGHT)
    (test-equal "and Right to the first" 0 (tui-notebook-current nb))
    (test-equal "a number key is used" #t (press nb #\3))
    (test-equal "and shows that page" 2 (tui-notebook-current nb))
    (test-equal "a number past the last page is not used" #f (press nb #\6))
    (test-equal "nor is 0" #f (press nb #\0))
    (press nb #\1)
    (test-equal "other keys are not used" #f (press nb #\x))
    (take-symbolic-actions!)

    (test-equal "the pointer over a label is not used" #f (move-mouse nb 2 22))
    (test-equal "but the notebook sees it" 1 (tui-notebook-hover nb))
    (test-equal "and draws the label in reverse" (list bg fg) (screen-colors 2 22))
    (test-equal "with the spaces either side" (list bg fg) (screen-colors 2 18))
    (test-equal "but not the line" (list fg bg) (screen-colors 2 17))
    (move-mouse nb 2 16)
    (test-equal "the pointer on the line is over no tab" #f (tui-notebook-hover nb))
    (move-mouse nb 2 34)
    (move-mouse nb 0 60)
    (test-equal "nor when it leaves the tab bar" #f (tui-notebook-hover nb))
    (test-equal "the old label is drawn normally again" (list fg bg) (screen-colors 2 22))
    (test-equal "nothing has changed the page" '() (changes))

    (test-equal "a click on a label is used" #t (click nb 2 36))
    (test-equal "and shows its page" '((2 "Quests")) (changes))
    (test-equal "a click on the line is not used" #f (click nb 2 16))
    (click nb 1 4)
    (test-equal "a click on a line of the box also chooses its tab" 0
      (tui-notebook-current nb))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Focus

(with-test-screen (10 40)
  (let* ([a1 (tui-button-new 0 0 1 10 "A1")]
         [a2 (tui-button-new 1 0 1 10 "A2")]
         [b1 (tui-button-new 0 0 1 10 "B1")]
         [all (tui-button-new 4 0 1 10 "All")]
         [nb (tui-notebook-new 7 0 3 40 (list (list "A" a1 a2) (list "B" b1) "C"))]
         [amap (action-map-new '())])
    (for-each (lambda (w)
                (action-map-add-action! amap (widget-action-handler) w)
                (action-map-add-focusable! amap w))
              (list a1 a2 b1 all))
    (tui-notebook-attach! nb amap)
    (test-assert "the widgets of other pages stop being focusable"
      (not (action-map-focusable? amap b1)))
    (test-assert "those of the current page stay"
      (every (lambda (w) (action-map-focusable? amap w)) (list a1 a2 all)))
    (press amap #\tab)
    (test-eq "Tab moves within the page" a2 (action-map-get-focus amap))
    (take-symbolic-actions!)
    (press amap KEY_RIGHT)
    (test-equal "keys the focused widget does not use reach the notebook"
      '((1 "B")) (changes))
    (test-eq "the new page's widget gets the focus" b1 (action-map-get-focus amap))
    (test-equal "number keys work whichever widget has the focus" #t (press amap #\1))
    (press amap #\2)
    (test-assert "and the old page's widgets stop being focusable"
      (not (or (action-map-focusable? amap a1) (action-map-focusable? amap a2))))
    (test-assert "widgets on no page are not affected" (action-map-focusable? amap all))
    (test-equal "a click where a hidden widget is goes nowhere" #f (click amap 1 4))
    (press amap KEY_RIGHT)
    (test-assert "on a page with no focusable widgets, others keep the focus"
      (memq (action-map-get-focus amap) (list all #f)))
    (click amap 8 5)
    (test-eq "going back gives the focus back to the widget that had it"
      a2 (action-map-get-focus amap))
    (take-symbolic-actions!)
    (press amap #\newline)
    (test-equal "and it gets the keys" '("A2")
      (filter-map (lambda (a) (and (eq? (car a) 'button-press) (cadr a)))
                  (take-symbolic-actions!)))))

(with-test-screen (10 40)
  (let* ([shared (tui-button-new 4 0 1 10 "Shared")]
         [a1 (tui-button-new 0 0 1 10 "A1")]
         [b1 (tui-button-new 0 0 1 10 "B1")]
         [nb (tui-notebook-new 7 0 3 40 (list (list "A" a1 shared) (list "B" b1 shared)))]
         [amap (action-map-new '())])
    (for-each (lambda (w)
                (action-map-add-action! amap (widget-action-handler) w)
                (action-map-add-focusable! amap w))
              (list a1 shared b1))
    (press amap #\tab)
    (tui-notebook-attach! nb amap)
    (test-assert "a widget on the page shown and on another stays focusable"
      (action-map-focusable? amap shared))
    (test-eq "and keeps the focus" shared (action-map-get-focus amap))
    (test-assert "while the other page's own widgets do not"
      (not (action-map-focusable? amap b1)))
    (tui-notebook-set-current! nb 1)
    (test-assert "on the other page it is still focusable" (action-map-focusable? amap shared))
    (test-eq "and keeps the focus there too" shared (action-map-get-focus amap))
    (test-assert "the first page's own widget stops being focusable"
      (not (action-map-focusable? amap a1)))
    (test-assert "and the second page's becomes focusable" (action-map-focusable? amap b1))
    (tui-notebook-set-current! nb 0)
    (test-assert "going back makes the first page's widgets focusable again"
      (and (action-map-focusable? amap a1) (action-map-focusable? amap shared)))))

(with-test-screen (12 40)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [nb (tui-notebook-new 0 0 1 40 '("One" "Two"))])
    (test-equal "page 1.0 is not page 1" 'wrong-type-arg
      (key (lambda () (tui-notebook-set-current! nb 1.0))))
    (test-equal "and the page is kept" 0 (tui-notebook-current nb))
    (test-equal "the widgets of a page there is not" 'out-of-range
      (key (lambda () (tui-notebook-page-widgets nb 2))))
    (test-equal "the tab position is top or bottom" 'wrong-type-arg
      (key (lambda () (tui-notebook-set-tab-position! nb 'left))))
    (test-equal "a page's widgets are widgets" 'wrong-type-arg
      (key (lambda () (tui-notebook-add-page! nb "Three" '(1 2)))))
    (test-equal "a new notebook's pages are labels" 'wrong-type-arg
      (key (lambda () (tui-notebook-new 0 0 1 40 '(one two)))))))

(test-end "tui-notebook")
