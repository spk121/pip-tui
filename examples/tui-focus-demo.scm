;; Two terminals and a menubar.  Tab and Shift-Tab move the keyboard
;; focus between the terminals; the focused one has a bright border and
;; is the only one that gets the arrow keys and Enter.  The menubar's
;; Q key works whichever terminal has the focus.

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

(define (make-terminal x text)
  (tui-terminal-new 1 x 19 40 text
                    #:border-type 'border-light
                    #:horizontal-padding 1
                    #:border-color COLOR_INDEX_PIPGREEN4
                    #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1
                    #:completion-cb
                    (lambda (TT)
                      (set! chosen (cons (tui-terminal-hotspot-cur TT) chosen)))))

(define left
  (make-terminal 0 "INVENTORY\n\nPress Tab to move to the other terminal.\n\n[Weapons]\n[Apparel]\n[Aid]"))
(define right
  (make-terminal 40 "DATA\n\nShift-Tab moves back.  Up, Down and Enter work only in the focused terminal.\n\n[Quests]\n[Workshops]\n[Stats]"))

(define menubar
  (tui-menubar-new 21 0 3 80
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
