;; The text input widgets: a one-line entry that submits on Enter, a
;; text area in which Enter starts a new line and the Send and Cancel
;; buttons submit, and a form, opened with a button, that takes over
;; the keyboard until it is submitted or cancelled.  What each one
;; sends is shown in the label at the bottom.
;;
;; Tab and Shift-Tab move the keyboard focus; Tab in the text area goes
;; to its buttons first.  The Quit button ends the demo.
;;
;; Each key, and each mouse click, makes a key click, if there is a
;; sound server.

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
             (pip-tui tui-entry)
             (pip-tui tui-text-area)
             (pip-tui tui-form)
             (pip-tui audio))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))
(display "\x1b[?1003h")
(force-output)

(audio-open)
(keyclick-attach!)

(define framed
  (list #:border-type 'border-light
        #:horizontal-padding 1
        #:border-color COLOR_INDEX_PIPGREEN4
        #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))

(define entry
  (apply tui-entry-new 0 0 1 1
         #:prompt "> "
         #:layout (lambda (lines cols) (list 1 2 3 (- cols 4)))
         framed))

(define area
  (apply tui-text-area-new 0 0 1 1
         #:buttons '("Send" "Cancel")
         #:layout (lambda (lines cols) (list 5 2 (- lines 13) (- cols 4)))
         framed))

(define form-button
  (apply tui-button-new 0 0 1 1 "Fill in a form"
         #:layout (lambda (lines cols) (list (- lines 7) 2 3 22))
         framed))

(define quit-button
  (apply tui-button-new 0 0 1 1 "Quit"
         #:layout (lambda (lines cols) (list (- lines 7) 26 3 12))
         framed))

(define status
  (tui-label-new 0 0 1 1
                 #:text "Type a command and press Enter."
                 #:border-type 'border-light
                 #:border-color COLOR_INDEX_PIPGREEN4
                 #:horizontal-padding 1
                 #:layout (lambda (lines cols) (list (- lines 4) 2 4 (- cols 4)))))

(define widgets (list entry area form-button quit-button status))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          widgets)
(for-each (lambda (w) (action-map-add-focusable! amap w))
          (list entry area form-button quit-button))

(define (say! fmt . args)
  (tui-label-set-text! status (apply format #f fmt args)))

(define (fill-in-form!)
  (let ([answers (tui-form-run
                  '((name "Name" 20)
                    (age "Age" 3 #:type (TYPE_INTEGER 0 1 150))
                    (code "Pass code" 8 #:password? #t))
                  #:title "Sign in")])
    (if answers
        (say! "The form gave ~s." answers)
        (say! "The form was cancelled."))))

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (when (symbolic-event? event)
                 (let ([data (event-get-data event)])
                   (case (car data)
                     [(entry-submit)
                      (say! "The entry sent ~s." (cadr data))
                      (tui-entry-set-text! entry "")]
                     [(text-area-submit)
                      (say! "The text area sent ~s." (cadr data))]
                     [(text-area-cancel)
                      (say! "The text area was cancelled.")
                      (tui-text-area-set-text! area "")]
                     [(button-press)
                      (cond
                       [(eq? (caddr data) form-button) (fill-in-form!)]
                       [(eq? (caddr data) quit-button)
                        (enqueue-symbolic-action 'main-loop-break #f)])])))
               #f)
             #f)
 #f)

(main-loop amap)
(keyclick-detach!)
(audio-close)
(display "\x1b[?1003l")
(force-output)
(endwin)
