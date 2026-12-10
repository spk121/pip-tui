;;; Tests of (pip-tui tui-button).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui event)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-button))

(test-begin "tui-button")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

(define (move-mouse target y x)
  (click target y x REPORT_MOUSE_POSITION))

(define (presses)
  (filter-map (lambda (a) (and (eq? (car a) 'button-press) (cadr a)))
              (take-symbolic-actions!)))

(with-test-screen (10 30)
  (let* ([b (tui-button-new 1 2 1 12 "OK")]
         [fg (widget-text-color b)]
         [bg (widget-bg-color b)])
    (take-symbolic-actions!)
    (test-equal "the label is centred in brackets"
      "   [ OK ]" (car (region 1 2 1 12)))
    (test-equal "and not highlighted" (list fg bg) (screen-colors 1 5))
    (test-equal "Enter is used" #t (press b #\newline))
    (test-equal "and presses the button" '("OK") (presses))
    (press b #\space)
    (test-equal "Space presses it too" '("OK") (presses))
    (test-equal "other keys are not used" #f (press b #\x))
    (test-equal "nothing else is sent" '() (presses))

    (test-equal "the pointer passing over is not used" #f (move-mouse b 1 6))
    (test-assert "but the button sees it" (tui-button-hover? b))
    (test-equal "and is highlighted" (list bg fg) (screen-colors 1 5))
    (test-equal "the whole label is highlighted" (list bg fg) (screen-colors 1 10))
    (test-equal "but not the space around it" (list fg bg) (screen-colors 1 4))
    (move-mouse b 5 20)
    (test-assert "the pointer leaving is seen too" (not (tui-button-hover? b)))
    (test-equal "and the highlight goes" (list fg bg) (screen-colors 1 5))

    (test-equal "a click is used" #t (click b 1 3))
    (let ([actions (take-symbolic-actions!)])
      (test-assert "it asks for the focus" (assq 'focus-request actions))
      (test-equal "and presses the button" '("OK" ())
        (list (cadr (assq 'button-press actions))
              (filter (lambda (a) (not (memq (car a) '(focus-request button-press))))
                      actions))))
    (test-equal "a click outside is not used" #f (click b 5 20))
    (test-equal "and presses nothing" '() (presses))

    (tui-button-set-label! b "Cancel")
    (test-equal "the label can change" "Cancel" (tui-button-label b))
    (test-equal "and is drawn again" " [ Cancel ]" (car (region 1 2 1 12)))
    (widget-hide! b)
    (test-equal "a hidden button ignores keys" #f (press b #\newline))
    (test-equal "and clicks" #f (click b 1 6))))

(with-test-screen (10 30)
  (let* ([b (tui-button-new 0 0 3 12 "OK" #:border-type 'border-light)]
         [other (tui-button-new 4 0 1 12 "Other")]
         [amap (action-map-new '())]
         [fg (widget-text-color b)]
         [bg (widget-bg-color b)])
    (test-equal "with a border, the label is in the middle"
      '("┌──────────┐" "│  [ OK ]  │" "└──────────┘") (region 0 0 3 12))
    (action-map-add-action! amap (widget-action-handler) b)
    (action-map-add-action! amap (widget-action-handler) other)
    (action-map-add-focusable! amap b)
    (action-map-add-focusable! amap other)
    (test-equal "the focused button is highlighted" (list bg fg) (screen-colors 1 5))
    (test-equal "the other is not" (list fg bg) (screen-colors 4 5))
    (press amap #\tab)
    (test-equal "Tab moves the highlight with the focus"
      (list (list fg bg) (list bg fg))
      (list (screen-colors 1 5) (screen-colors 4 5)))
    (take-symbolic-actions!)
    (press amap #\newline)
    (test-equal "Enter presses only the focused button" '("Other") (presses))))

(with-test-screen (10 30)
  (let ([b (tui-button-new 0 0 1 6 "Wide label")])
    (test-equal "a label too wide for the button ends with an ellipsis"
      "[ Wid…" (car (region 0 0 1 6)))))

(with-test-screen (10 30)
  (let ([b (tui-button-new 0 0 1 12 "OK" #:horizontal-alignment 'left)])
    (test-equal "the label can be at the left" "[ OK ]" (car (region 0 0 1 12)))))

(with-test-screen (10 30)
  (let ([b (tui-button-new 0 0 2 16 "One\nTwo\tX\x07")])
    (test-equal "line breaks, tabs and other controls cannot move the cursor"
      '(" [ One Two X␇ ]" "") (region 0 0 2 16))))

(with-test-screen (10 30)
  (let* ([b (tui-button-new 1 2 1 12 "OK")]
         [seen '()]
         [note-hover! (lambda (w) (set! seen (cons (list 'hover w) seen)))]
         [note-press! (lambda (w) (set! seen (cons (list 'press w) seen)))])
    (add-hook! button-hover-hook note-hover!)
    (add-hook! button-press-hook note-press!)
    (move-mouse b 1 6)
    (test-equal "the pointer coming over the button runs button-hover-hook"
      (list (list 'hover b)) seen)
    (set! seen '())
    (move-mouse b 1 7)
    (test-equal "but not as it moves about on it" '() seen)
    (move-mouse b 5 20)
    (move-mouse b 1 6)
    (test-equal "and again when it comes back" (list (list 'hover b)) seen)
    (set! seen '())
    (press b #\newline)
    (test-equal "a key press runs button-press-hook" (list (list 'press b)) seen)
    (set! seen '())
    (click b 1 6)
    (test-equal "so does a click" (list (list 'press b)) seen)
    (set! seen '())
    (widget-hide! b)
    (move-mouse b 5 20)
    (move-mouse b 1 6)
    (click b 1 6)
    (test-equal "a hidden button runs neither" '() seen)
    (remove-hook! button-hover-hook note-hover!)
    (remove-hook! button-press-hook note-press!)
    (take-symbolic-actions!)))

(with-test-screen (5 30)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [b (tui-button-new 0 0 1 10 "OK")])
    (test-equal "a button's label is a string" 'wrong-type-arg
      (key (lambda () (tui-button-set-label! b 'ok))))
    (test-equal "and is kept" "OK" (tui-button-label b))))

(test-end "tui-button")
