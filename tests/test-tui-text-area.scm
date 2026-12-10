;;; Tests of (pip-tui tui-text-area).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui event)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-button)
             (pip-tui tui-text-area))

(test-begin "tui-text-area")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

(define (actions kind)
  (filter-map (lambda (a) (and (eq? (car a) kind) (cadr a)))
              (take-symbolic-actions!)))

(define (type A str)
  (apply press A (string->list str)))

(define (move-mouse target y x)
  (click target y x REPORT_MOUSE_POSITION))

;; Register the widgets with an action map, all focusable, the first
;; with the focus.
(define (focusable . widgets)
  (let ([amap (action-map-new '())])
    (for-each (lambda (w)
                (action-map-add-action! amap (widget-action-handler) w)
                (action-map-add-focusable! amap w))
              widgets)
    amap))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(with-test-screen (10 30)
  (let ([a (tui-text-area-new 0 0 8 24 #:text "Day 1.\nThe hatch door opened."
                              #:border-type 'border-light)])
    (test-equal "the text, a blank line, and the buttons"
      '("┌──────────────────────┐"
        "│Day 1.                │"
        "│The hatch door opened.│"
        "│                      │"
        "│                      │"
        "│                      │"
        "│  [ OK ]  [ Cancel ]  │"
        "└──────────────────────┘")
      (region 0 0 8 24))
    (test-equal "the lines" '("Day 1." "The hatch door opened.") (tui-text-area-lines a))
    (test-equal "the cursor starts at the start" '(0 0) (tui-text-area-cursor a))))

(with-test-screen (10 30)
  (let ([a (tui-text-area-new 0 0 3 10 #:text "one\ntwo" #:buttons '())])
    (test-equal "without buttons, the text has all the lines"
      '("one" "two" "") (region 0 0 3 10))))

(with-test-screen (10 30)
  (let ([a (tui-text-area-new 0 0 5 12 #:border-type 'border-light)])
    (test-equal "buttons are clipped inside a narrow border"
      '("│[ OK ]  […│" "└──────────┘") (region 3 0 2 12))
    (move-mouse a 3 10)
    (test-equal "the visible clipped button is hit" 1 (tui-text-area-hover a))
    (move-mouse a 3 11)
    (test-equal "the border is not part of the button" #f (tui-text-area-hover a))
    (take-symbolic-actions!)
    (click a 3 10)
    (test-equal "clicking the clipped button cancels" '("") (actions 'text-area-cancel))))

(test-error "more than two buttons is an error" #t
  (with-test-screen (10 30)
    (tui-text-area-new 0 0 3 10 #:buttons '("A" "B" "C"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Editing

(with-test-screen (10 30)
  (let ([a (tui-text-area-new 0 0 6 20)])
    (take-symbolic-actions!)
    (type a "Hello")
    (test-equal "typing inserts text" "Hello" (tui-text-area-text a))
    (test-equal "and sends changes" '("H" "He" "Hel" "Hell" "Hello")
      (actions 'text-area-change))
    (test-equal "Enter is used" #t (press a #\newline))
    (type a "World")
    (test-equal "and starts a new line" "Hello\nWorld" (tui-text-area-text a))
    (test-equal "the cursor follows" '(1 5) (tui-text-area-cursor a))
    (test-equal "both lines show" '("Hello" "World") (region 0 0 2 20))
    (test-equal "Enter does not submit" '() (actions 'text-area-submit))
    (press a KEY_UP)
    (test-equal "Up moves to the line above" '(0 5) (tui-text-area-cursor a))
    (press a KEY_LEFT KEY_LEFT #\newline)
    (test-equal "Enter in the middle of a line splits it" '("Hel" "lo" "World")
      (tui-text-area-lines a))
    (press a KEY_BACKSPACE)
    (test-equal "Backspace at the start of a line joins it to the one above"
      '(("Hello" "World") (0 3)) (list (tui-text-area-lines a) (tui-text-area-cursor a)))
    (press a KEY_END KEY_DC)
    (test-equal "Delete at the end of a line joins the next to it"
      '("HelloWorld") (tui-text-area-lines a))
    (press a KEY_BACKSPACE KEY_HOME KEY_DC)
    (test-equal "Backspace and Delete within a line" "ellWorld" (tui-text-area-text a))
    (press a #\enq)
    (test-equal "Ctrl-E moves to the end of the line" '(0 8) (tui-text-area-cursor a))
    (press a #\soh)
    (test-equal "Ctrl-A to the start" '(0 0) (tui-text-area-cursor a))
    (take-symbolic-actions!)
    (press a KEY_BACKSPACE KEY_LEFT KEY_UP)
    (test-equal "at the very start, Backspace, Left and Up do nothing"
      '((0 0) ()) (list (tui-text-area-cursor a) (actions 'text-area-change)))
    (tui-text-area-set-text! a "ab\nc")
    (press a KEY_END KEY_RIGHT)
    (test-equal "Right at the end of a line goes to the next" '(1 0) (tui-text-area-cursor a))
    (press a KEY_LEFT)
    (test-equal "Left at the start of a line goes to the end of the one above" '(0 2)
      (tui-text-area-cursor a))
    (press a KEY_DOWN)
    (test-equal "Down keeps to the column, or the end of a shorter line" '(1 1)
      (tui-text-area-cursor a))
    (press a KEY_DOWN KEY_RIGHT KEY_DC)
    (test-equal "at the very end, Down, Right and Delete do nothing" '((1 1) "ab\nc")
      (list (tui-text-area-cursor a) (tui-text-area-text a)))
    (test-equal "other control keys are not used" #f (press a #\stx))))

(with-test-screen (10 30)
  (let ([a (tui-text-area-new 0 0 5 8 #:buttons '()
                              #:text "1\n2\n3\n4\n5\n6\n7\n8\n9")])
    (press a KEY_NPAGE)
    (test-equal "Page Down moves down a screenful, and scrolls" '(5 0)
      (tui-text-area-cursor a))
    (test-equal "keeping the cursor in view" '("2" "3" "4" "5" "6") (region 0 0 5 8))
    (press a KEY_NPAGE)
    (test-equal "but not past the last line" '(8 0) (tui-text-area-cursor a))
    (press a KEY_PPAGE)
    (test-equal "Page Up moves up a screenful" '(3 0) (tui-text-area-cursor a))
    (tui-text-area-set-cursor! a 0 0)
    (test-equal "moving to the top scrolls back" '("1" "2" "3" "4" "5") (region 0 0 5 8))
    (tui-text-area-set-text! a "short\nand a much longer line")
    (tui-text-area-set-cursor! a 1 22)
    (test-equal "long lines scroll sideways, all together"
      '("" "er line") (region 0 0 2 8))))

(with-test-screen (10 30)
  (let ([a (tui-text-area-new 0 0 2 4 #:buttons '() #:text "日ab\n1234")])
    (tui-text-area-set-cursor! a 1 4)
    (test-equal "a partly scrolled wide character leaves its remaining cell blank"
      " ab " (car (screen-region 0 0 1 4)))
    (click a 0 1)
    (test-equal "the displayed character agrees with mouse hit testing" '(0 1)
      (tui-text-area-cursor a))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The cursor, buttons and focus

(with-test-screen (12 30)
  (let* ([a (tui-text-area-new 0 0 6 24 #:text "abc")]
         [other (tui-button-new 8 0 1 10 "Other")]
         [amap (focusable a other)]
         [fg (widget-text-color a)]
         [bg (widget-bg-color a)])
    (test-equal "with the focus, the cursor is a cell in reverse" (list bg fg)
      (screen-colors 0 0))
    (test-equal "the buttons are not highlighted"
      (list (list fg bg) (list fg bg)) (list (screen-colors 5 5) (screen-colors 5 13)))
    (test-equal "Tab is used in the text" #t (press amap #\tab))
    (test-equal "and goes to the first button" 0 (tui-text-area-part a))
    (test-equal "which is highlighted" (list bg fg) (screen-colors 5 5))
    (test-equal "while the cursor is not shown" (list fg bg) (screen-colors 0 0))
    (take-symbolic-actions!)
    (press amap #\newline)
    (test-equal "Enter on the first button submits the text" '("abc")
      (actions 'text-area-submit))
    (press amap KEY_RIGHT)
    (test-equal "Right goes to the other button" 1 (tui-text-area-part a))
    (press amap #\space)
    (test-equal "Space on the second button cancels" '("abc") (actions 'text-area-cancel))
    (press amap KEY_BTAB)
    (test-equal "Shift-Tab goes back a button" 0 (tui-text-area-part a))
    (press amap KEY_BTAB)
    (test-equal "and back to the text" #f (tui-text-area-part a))
    (press amap #\tab #\tab)
    (test-equal "Tab goes to the next button" 1 (tui-text-area-part a))
    (press amap #\tab)
    (test-eq "and from the last button to the next widget" other (action-map-get-focus amap))
    (press amap KEY_BTAB)
    (test-eq "coming back" a (action-map-get-focus amap))
    (test-equal "starts in the text" #f (tui-text-area-part a))
    (press amap KEY_BTAB)
    (test-eq "Shift-Tab in the text goes to the previous widget" other
      (action-map-get-focus amap))))

(with-test-screen (12 30)
  (let* ([a (tui-text-area-new 0 0 6 24 #:text "abc\ndef")]
         [fg (widget-text-color a)]
         [bg (widget-bg-color a)])
    (take-symbolic-actions!)
    (test-equal "the pointer passing over a button is not used" #f (move-mouse a 5 14))
    (test-equal "but highlights it" 1 (tui-text-area-hover a))
    (test-equal "in reverse" (list bg fg) (screen-colors 5 14))
    (move-mouse a 5 10)
    (test-equal "the gap between the buttons is over neither" #f (tui-text-area-hover a))
    (test-equal "a click on the first button is used" #t (click a 5 4))
    (let ([acts (take-symbolic-actions!)])
      (test-assert "it asks for the focus" (assq 'focus-request acts))
      (test-equal "and submits" '("abc\ndef")
        (filter-map (lambda (x) (and (eq? (car x) 'text-area-submit) (cadr x))) acts)))
    (click a 1 2)
    (test-equal "a click in the text moves the cursor there" '(1 2) (tui-text-area-cursor a))
    (test-equal "and puts the keyboard back in the text" #f (tui-text-area-part a))
    (click a 3 1)
    (test-equal "a click below the last line goes to its end" '(1 3)
      (tui-text-area-cursor a))
    (click a 0 0 BUTTON5_PRESSED)
    (test-equal "the wheel moves the cursor" '(1 3) (tui-text-area-cursor a))
    (click a 0 0 BUTTON4_PRESSED)
    (test-equal "up and down" '(0 3) (tui-text-area-cursor a))
    (test-equal "a click outside is not used" #f (click a 9 0))))

(with-test-screen (12 30)
  (let ([a (tui-text-area-new 0 0 6 24 #:text "x")])
    (tui-text-area-set-buttons! a '("Save"))
    (test-equal "the buttons can change" "        [ Save ]" (car (region 5 0 1 24)))
    (test-error "but not to more than two" #t (tui-text-area-set-buttons! a '("A" "B" "C")))))

(with-test-screen (12 40)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [a (tui-text-area-new 0 0 6 20 #:text "one\ntwo")])
    (test-equal "the cursor's line is an integer" 'wrong-type-arg
      (key (lambda () (tui-text-area-set-cursor! a 0.5 1))))
    (test-equal "and is kept" '(0 0) (tui-text-area-cursor a))
    (test-equal "the text is a string" 'wrong-type-arg
      (key (lambda () (tui-text-area-set-text! a '("one" "two")))))))

(test-end "tui-text-area")
