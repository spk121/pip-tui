;; Two terminals and a menubar.  Tab and Shift-Tab move the keyboard
;; focus between the terminals; the focused one has a bright border and
;; is the only one that gets the arrow keys and Enter.  The menubar's
;; Q key works whichever terminal has the focus.
;;
;; Each widget has a #:layout procedure, so the screen re-lays itself
;; out when the terminal window is resized: the terminals share the
;; width and the menubar keeps to the bottom three lines.

(use-modules (ncurses curses)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-action)
             (pip-tui tui-widget)
             (pip-tui tui-terminal)
             (pip-tui tui-menubar))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)

(define chosen '())

(define (make-terminal layout text)
  (tui-terminal-new 0 0 1 1 text
                    #:layout layout
                    #:border-type 'border-light
                    #:horizontal-padding 1
                    #:border-color COLOR_INDEX_PIPGREEN4
                    #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1
                    #:completion-cb
                    (lambda (TT)
                      (set! chosen (cons (tui-terminal-hotspot-cur TT) chosen)))))

(define left
  (make-terminal (lambda (lines cols)
                   (list 0 0 (- lines 3) (quotient cols 2)))
                 "INVENTORY\n\nPress Tab to move to the other terminal.\n\n[Weapons]\n[Apparel]\n[Aid]"))
(define right
  (make-terminal (lambda (lines cols)
                   (list 0 (quotient cols 2)
                         (- lines 3) (- cols (quotient cols 2))))
                 "DATA\n\nShift-Tab moves back.  Up, Down and Enter work only in the focused terminal.\n\n[Quests]\n[Workshops]\n[Stats]"))

(define menubar
  (tui-menubar-new 0 0 1 1
                   #:layout (lambda (lines cols) (list (- lines 3) 0 3 cols))
                   #:border-type 'border-light
                   #:horizontal-alignment 'center
                   #:key-label-alist '((#\q . "QUIT"))))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          (list left right menubar))
(action-map-add-focusable! amap left)
(action-map-add-focusable! amap right)

;; Quit when the menubar reports Q.
(action-map-add-action!
 amap
 (action-new "quit" #t #f
             (lambda (target event state)
               (when (and (symbolic-event? event)
                          (eq? 'menubar-keypress (car (event-get-data event)))
                          (eqv? #\q (cadr (event-get-data event))))
                 (enqueue-symbolic-action 'main-loop-break #f))
               #f)
             #f)
 #f)

(main-loop amap)
(endwin)
(format #t "Links chosen: ~a~%" (reverse chosen))
