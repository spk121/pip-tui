;;; Tests of (pip-tui tui-dialog).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui event)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-button)
             (pip-tui tui-dialog))

(test-begin "tui-dialog")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

(define (move-mouse target y x)
  (click target y x REPORT_MOUSE_POSITION))

(define (closes)
  "The (INDEX LABEL) of each dialog-close action sent since last time."
  (filter-map (lambda (a) (and (eq? (car a) 'dialog-close)
                               (list (cadr a) (caddr a))))
              (take-symbolic-actions!)))

(define door
  '("The door is locked." "Use a bobby pin to pick the lock?"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(with-test-screen (10 32)
  (let* ([d (tui-dialog-new 1 2 8 28 door #:buttons '("Yes" "No")
                            #:border-type 'border-light #:horizontal-padding 1)]
         [fg (widget-text-color d)]
         [bg (widget-bg-color d)])
    (test-equal "paragraphs are wrapped, centred and separated by a blank line"
      '("┌──────────────────────────┐"
        "│   The door is locked.    │"
        "│                          │"
        "│ Use a bobby pin to pick  │"
        "│        the lock?         │"
        "│                          │"
        "│     [ Yes ]  [ No ]      │"
        "└──────────────────────────┘")
      (region 1 2 8 28))
    (test-equal "the first button is selected" 0 (tui-dialog-selected d))
    (test-equal "and drawn in reverse" (list bg fg) (screen-colors 7 8))
    (test-equal "the other is not" (list fg bg) (screen-colors 7 17))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 0 0 5 20 "One\nTwo" #:buttons '("OK"))])
    (test-equal "a newline in a string starts a new line"
      '("        One" "        Two" "" "" "       [ OK ]")
      (region 0 0 5 20))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 0 0 4 24 "Too much text to fit in the space above the button"
                           #:buttons '("OK"))])
    (test-equal "text that does not fit ends with a vertical ellipsis"
      '("Too much text to fit in" "⋮" "" "         [ OK ]")
      (region 0 0 4 24))))

(with-test-screen (10 32)
  (let* ([d (tui-dialog-new 0 0 5 20 "Terminal locked." #:buttons '()
                            #:border-type 'border-light)]
         [fg (widget-text-color d)]
         [bg (widget-bg-color d)])
    (test-equal "with no buttons, [x] is at the top right of the box"
      '("┌───────────────[x]┐" "│ Terminal locked. │" "│                  │")
      (region 0 0 3 20))
    (test-equal "it has no selected button" #f (tui-dialog-selected d))
    (test-equal "[x] is not highlighted" (list fg bg) (screen-colors 0 16))
    (test-equal "the pointer passing over [x] is not used" #f (move-mouse d 0 16))
    (test-assert "but highlights it" (tui-dialog-close-hover? d))
    (test-equal "in reverse" (list bg fg) (screen-colors 0 16))
    (move-mouse d 0 14)
    (test-assert "the pointer moving off [x] removes the highlight"
      (not (tui-dialog-close-hover? d)))
    (move-mouse d 0 17)
    (move-mouse d 7 30)
    (test-assert "as does leaving the dialog" (not (tui-dialog-close-hover? d)))
    (take-symbolic-actions!)
    (test-equal "a click elsewhere in the dialog is used" #t (click d 2 5))
    (test-equal "but does not close it" '() (closes))
    (test-equal "clicking [x] is used" #t (click d 0 17))
    (test-equal "and closes the dialog without a button" '((#f #f)) (closes))
    (test-assert "which hides it" (widget-hidden? d))
    (test-equal "and the screen under it shows again" "" (car (region 0 0 1 20)))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 0 0 4 20 "No border here, and no buttons." #:buttons '())])
    (test-equal "without a border, [x] has the top line to itself"
      '("                 [x]" "No border here, and" "    no buttons.")
      (region 0 0 3 20))
    (click d 0 18)
    (test-equal "and closes the dialog" '((#f #f)) (closes))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 0 0 4 20 "Hello" #:buttons '() #:border-type 'border-light)])
    (take-symbolic-actions!)
    (press d #\newline)
    (test-equal "with no buttons, Enter closes the dialog" '((#f #f)) (closes))))

(test-error "more than two buttons is an error" #t
  (with-test-screen (10 32)
    (tui-dialog-new 0 0 4 20 "Hello" #:buttons '("A" "B" "C"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Choosing a button

(with-test-screen (10 32)
  (let* ([d (tui-dialog-new 1 2 8 28 door #:buttons '("Yes" "No")
                            #:border-type 'border-light #:horizontal-padding 1)]
         [fg (widget-text-color d)]
         [bg (widget-bg-color d)])
    (take-symbolic-actions!)
    (test-equal "Right is used" #t (press d KEY_RIGHT))
    (test-equal "and selects the next button" 1 (tui-dialog-selected d))
    (test-equal "which is drawn in reverse"
      (list (list fg bg) (list bg fg))
      (list (screen-colors 7 8) (screen-colors 7 17)))
    (press d KEY_RIGHT)
    (test-equal "Right wraps around" 0 (tui-dialog-selected d))
    (press d KEY_LEFT)
    (test-equal "Left too" 1 (tui-dialog-selected d))
    (press d #\tab)
    (test-equal "Tab selects the next button" 0 (tui-dialog-selected d))
    (press d KEY_BTAB)
    (test-equal "Shift-Tab the previous" 1 (tui-dialog-selected d))
    (test-equal "other keys are not used by a dialog that is not open" #f (press d #\x))
    (test-equal "nothing has closed it" '() (closes))
    (press d #\newline)
    (test-equal "Enter presses the selected button" '((1 "No")) (closes))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 1 2 8 28 door #:buttons '("Yes" "No") #:default-button 1
                           #:border-type 'border-light #:horizontal-padding 1)])
    (test-equal "the default button is selected at first" 1 (tui-dialog-selected d))
    (take-symbolic-actions!)
    (press d #\esc)
    (test-equal "Escape closes the dialog without a button" '((#f #f)) (closes))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 1 2 8 28 door #:buttons '("Yes" "No")
                           #:border-type 'border-light #:horizontal-padding 1)])
    (take-symbolic-actions!)
    (test-equal "the pointer passing over a button is not used" #f (move-mouse d 7 17))
    (test-equal "but selects it" 1 (tui-dialog-selected d))
    (move-mouse d 7 15)
    (test-equal "the gap between the buttons selects neither" 1 (tui-dialog-selected d))
    (move-mouse d 7 13)
    (test-equal "the last cell of a button selects it" 0 (tui-dialog-selected d))
    (test-equal "nothing has closed it" '() (closes))
    (test-equal "a click on a button is used" #t (click d 7 19))
    (test-equal "and presses it" '((1 "No")) (closes))
    (test-equal "a click outside a dialog that is not open is not used" #f
      (begin (widget-show! d) (click d 0 0)))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 0 0 5 20 "Hello" #:buttons '("Yes" "No"))])
    (tui-dialog-set-buttons! d '("OK"))
    (test-equal "the buttons can change" '("OK") (tui-dialog-buttons d))
    (test-equal "and are drawn again" "       [ OK ]" (car (region 4 0 1 20)))
    (tui-dialog-set-text! d "Bye")
    (test-equal "the text can change" "        Bye" (car (region 0 0 1 20)))
    (test-error "but not to more than two buttons" #t
      (tui-dialog-set-buttons! d '("A" "B" "C")))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 0 0 5 20 "Hello" #:buttons '("Yes" "No") #:default-button 1)]
        [amap (action-map-new '())])
    (tui-dialog-set-buttons! d '("OK"))
    (tui-dialog-open! d amap)
    (test-equal "a default button that no longer exists selects the last one"
      0 (tui-dialog-selected d))
    (take-symbolic-actions!)
    (press amap #\newline)
    (test-equal "which Enter presses" '((0 "OK")) (closes))))

(with-test-screen (10 32)
  (let ([d (tui-dialog-new 0 0 5 20 "Hello" #:buttons '("Yes" "No") #:default-button 7)])
    (test-equal "so does a default button past the end" 1 (tui-dialog-selected d))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Modal dialogs

(with-test-screen (12 32)
  (let* ([under (tui-button-new 10 0 1 12 "Under")]
         [d (tui-dialog-new 1 2 8 28 door #:buttons '("Yes" "No")
                            #:border-type 'border-light #:horizontal-padding 1)]
         [amap (action-map-new '())])
    (widget-hide! d)
    (action-map-add-action! amap (widget-action-handler) under)
    (action-map-add-focusable! amap under)
    (take-symbolic-actions!)
    (tui-dialog-open! d amap)
    (test-assert "opening shows the dialog" (not (widget-hidden? d)))
    (test-assert "and it is open" (tui-dialog-open? d))
    (test-eq "it takes the focus" d (action-map-get-focus amap))
    (test-equal "keys it does not use go nowhere else" #t (press amap #\x))
    (press amap #\tab)
    (test-equal "Tab moves between its buttons, not the focus" 1 (tui-dialog-selected d))
    (test-eq "so the focus stays" d (action-map-get-focus amap))
    (test-equal "clicks outside it go nowhere" #t (click amap 10 3))
    (test-equal "so the widget under it is not pressed" '()
      (filter (lambda (a) (eq? (car a) 'button-press)) (take-symbolic-actions!)))
    (test-equal "the pointer passing over a button selects it" 0
      (begin (move-mouse amap 7 9) (tui-dialog-selected d)))
    (click amap 7 19)
    (test-equal "a click on a button closes it" '((1 "No")) (closes))
    (test-assert "and it is no longer open" (not (tui-dialog-open? d)))
    (test-assert "and hidden" (widget-hidden? d))
    (test-eq "the focus goes back" under (action-map-get-focus amap))
    (test-assert "and it is no longer focusable" (not (action-map-focusable? amap d)))
    (test-equal "keys reach the widget under it again" #t (press amap #\newline))
    (test-equal "which is pressed" '("Under")
      (filter-map (lambda (a) (and (eq? (car a) 'button-press) (cadr a)))
                  (take-symbolic-actions!)))
    (tui-dialog-open! d amap)
    (test-equal "it opens again with the default button selected" 0 (tui-dialog-selected d))
    (press amap #\esc)
    (test-equal "Escape closes it" '((#f #f)) (closes))
    (test-eq "and the focus goes back again" under (action-map-get-focus amap))))

(with-test-screen (12 40)
  (let* ([key (lambda (thunk)
                (catch #t (lambda () (thunk) 'no-error)
                  (lambda (k . args) k)))]
         [amap (action-map-new '())]
         [d (tui-dialog-new 0 0 5 20 "Sure?" #:buttons '("Yes" "No"))])
    (tui-dialog-open! d amap)
    (test-equal "closing with a button there is not is refused" 'out-of-range
      (key (lambda () (tui-dialog-close! d 2))))
    (test-assert "and leaves the dialog open" (tui-dialog-open? d))
    (test-assert "and shown" (not (widget-hidden? d)))
    (tui-dialog-close! d 1)
    (test-equal "a dialog opens in an action map" 'wrong-type-arg
      (key (lambda () (tui-dialog-open! d 'amap))))
    (test-equal "its text is a string" 'wrong-type-arg
      (key (lambda () (tui-dialog-set-text! d 42))))
    (test-equal "a centred dialog has a size" 'wrong-type-arg
      (key (lambda () (tui-dialog-centered 0 10))))))

(test-end "tui-dialog")
