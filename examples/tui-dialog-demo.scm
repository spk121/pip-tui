;; Three buttons, each of which opens a dialog: one with two buttons,
;; one with one button, and one with none, which has [x] to close it.
;; Tab and Shift-Tab move the focus between the buttons; Enter, Space
;; or a click presses one.  While a dialog is open it takes every key
;; and click: Left and Right select its buttons, as does moving the
;; mouse over them, and Escape closes it.  The label shows how the last
;; dialog closed.  Q quits.

(use-modules (srfi srfi-1)
             (ncurses curses)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-action)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             (pip-tui tui-button)
             (pip-tui tui-dialog)
             (pip-tui tui-menubar))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))
;; Ask the terminal to report the pointer moving with no button held,
;; so that buttons are highlighted on hover.
(display "\x1b[?1003h")
(force-output)

(define (make-button row label)
  (tui-button-new 0 0 1 1 label
                  #:layout (lambda (lines cols)
                             (list (+ 2 (* 4 row)) (- (quotient cols 2) 10) 3 20))
                  #:border-type 'border-light
                  #:border-color COLOR_INDEX_PIPGREEN4
                  #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))

(define buttons
  (list (make-button 0 "Locked door")
        (make-button 1 "Data tape")
        (make-button 2 "Terminal")))

(define dialogs
  (list (tui-dialog-new 0 0 1 1
                        '("The door is locked."
                          "Use a bobby pin to pick the lock?")
                        #:buttons '("Yes" "No")
                        #:layout (tui-dialog-centered 8 34)
                        #:border-type 'border-double
                        #:horizontal-padding 2)
        (tui-dialog-new 0 0 1 1
                        '("You found a data tape: \"Recipe for Fizz-Cola Quasar\"."
                          "It has been added to your inventory.")
                        #:buttons '("OK")
                        #:layout (tui-dialog-centered 10 36)
                        #:border-type 'border-light
                        #:horizontal-padding 2)
        (tui-dialog-new 0 0 1 1
                        "TERMINAL LOCKED\n\nPlease contact an administrator."
                        #:buttons '()
                        #:layout (tui-dialog-centered 7 36)
                        #:border-type 'border-light
                        #:horizontal-padding 1)))
(for-each widget-hide! dialogs)

(define status
  (tui-label-new 0 0 1 1
                 #:text "Press a button."
                 #:horizontal-alignment 'center
                 #:layout (lambda (lines cols) (list 14 0 1 cols))))

(define menubar
  (tui-menubar-new 0 0 1 1
                   #:layout (lambda (lines cols) (list (- lines 3) 0 3 cols))
                   #:border-type 'border-light
                   #:horizontal-alignment 'center
                   #:key-label-alist '((#\q . "QUIT"))))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          (append buttons dialogs (list status menubar)))
(for-each (lambda (b) (action-map-add-focusable! amap b)) buttons)

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (when (symbolic-event? event)
                 (let ([data (event-get-data event)])
                   (case (car data)
                     [(button-press)
                      (let ([i (list-index (lambda (b) (eq? b (caddr data))) buttons)])
                        (when i
                          (tui-dialog-open! (list-ref dialogs i) amap)))]
                     [(dialog-close)
                      (tui-label-set-text!
                       status
                       (if (cadr data)
                           (format #f "You chose ~a." (caddr data))
                           "You closed the dialog."))]
                     [(menubar-keypress)
                      (when (eqv? #\q (cadr data))
                        (enqueue-symbolic-action 'main-loop-break #f))])))
               #f)
             #f)
 #f)

(main-loop amap)
(display "\x1b[?1003l")
(force-output)
(endwin)
