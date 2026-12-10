;; A wrist-computer notebook: five pages chosen with the tabs along the
;; bottom of the screen.  Click a label, or press 1 to 5, to change the
;; page; labels light up as the mouse moves over them.  Left and Right
;; change the page too, except while a list menu has the focus, since
;; it uses them to scroll sideways.  Tab
;; and Shift-Tab move the keyboard focus between the widgets of the
;; page shown, and each page remembers which of its widgets had it.
;;
;;   t  move the tabs to the top or back to the bottom
;;   b  draw the current tab in a box, or not
;;   q  quit

(use-modules (srfi srfi-1)
             (ncurses curses)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-action)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             (pip-tui tui-list-menu)
             (pip-tui tui-progress-bar)
             (pip-tui tui-terminal)
             (pip-tui tui-button)
             (pip-tui tui-notebook))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))
;; Ask the terminal to report the pointer moving with no button held,
;; so that the labels light up on hover.
(display "\x1b[?1003h")
(force-output)

;; Where the tabs are, and how tall the tab bar is.
(define tabs-top? #f)
(define boxed? #t)
(define (bar-height) (tui-notebook-bar-height boxed?))

;; The space for the pages: the screen less the tab bar.
(define (page-area lines cols)
  (list (if tabs-top? (bar-height) 0) 0 (- lines (bar-height)) cols))

;; A layout for a page widget: a part of the page area.
(define (in-page proc)
  (lambda (lines cols)
    (apply proc (page-area lines cols))))

(define (border-props)
  (list #:border-type 'border-light
        #:horizontal-padding 1
        #:border-color COLOR_INDEX_PIPGREEN4
        #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))

;; Local Map
(define map-label
  (tui-label-new 0 0 1 1
                 #:text "        .-.\n   .---'   '--.     *  SHELTER 9\n  /  OLD MILL   \\\n  '---.  .-----'\n       \\/  .\n           .  *  FAIRVIEW\n"
                 #:layout (in-page (lambda (y x h w) (list (+ y 1) (+ x 2) (- h 2) (- w 4))))))

;; World Map
(define world-label
  (tui-label-new 0 0 1 1
                 #:text "THE EASTERN ZONE\n\nLocations discovered: 27\nLocations cleared: 9"
                 #:horizontal-alignment 'center
                 #:vertical-alignment 'center
                 #:layout (in-page (lambda (y x h w) (list y x h w)))))

;; Quests
(define quests
  (tui-alphabetical-list-menu-new 0 0 1 1
                                  '("Into the Fog" "Jewel of the Coast"
                                    "An Unlikely Ally" "Following the Trail"
                                    ("Old Friends" #:disabled #t) "Mind Games")
                                  #:layout (in-page (lambda (y x h w)
                                                      (list (+ y 1) (+ x 1) (- h 2) (quotient w 2))))
                                  #:border-type 'border-light
                                  #:horizontal-padding 1
                                  #:border-color COLOR_INDEX_PIPGREEN4
                                  #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))
(define quest-text
  (tui-label-new 0 0 1 1
                 #:text "Choose a quest."
                 #:layout (in-page (lambda (y x h w)
                                     (list (+ y 2) (+ x 3 (quotient w 2))
                                           (- h 4) (- w (quotient w 2) 5))))))

;; Notes
(define notes
  (apply tui-terminal-new 0 0 1 1
         "Day 1.  The shelter door opened at last.\n\n[Read the next entry]\n[Delete the data tape]"
         #:layout (in-page (lambda (y x h w) (list (+ y 1) (+ x 1) (- h 2) (- w 2))))
         (border-props)))

;; Radio
(define stations
  (apply tui-list-menu-new 0 0 1 1
         '("Harbor City Radio" "Evening Classics" "Free Settlers Radio"
           ("Emergency Beacon" #:disabled #t))
         #:layout (in-page (lambda (y x h w) (list (+ y 1) (+ x 1) 8 (quotient w 2))))
         (border-props)))
(define volume
  (tui-progress-bar-new 0 0 1 1 #:fraction 0.6
                        #:layout (in-page (lambda (y x h w)
                                            (list (+ y 10) (+ x 2) 1 (- (quotient w 2) 2))))))
(define tune
  (apply tui-button-new 0 0 1 1 "Tune"
         #:layout (in-page (lambda (y x h w)
                             (list (+ y 1) (+ x 3 (quotient w 2)) 3 14)))
         (border-props)))

(define notebook
  (tui-notebook-new 0 0 1 1
                    (list (list "Local Map" map-label)
                          (list "World Map" world-label)
                          (list "Quests" quests quest-text)
                          (list "Notes" notes)
                          (list "Radio" stations volume tune))
                    #:layout (lambda (lines cols)
                               (list (if tabs-top? 0 (- lines (bar-height)))
                                     0 (bar-height) cols))
                    #:line-color COLOR_INDEX_PIPGREEN4))

(define page-widgets
  (list map-label world-label quests quest-text notes stations volume tune))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          page-widgets)
(for-each (lambda (w) (action-map-add-focusable! amap w))
          (list quests notes stations tune))
(tui-notebook-attach! notebook amap)

(define (relayout!)
  ;; Apply every layout again, after the tab bar moved or changed
  ;; height.
  (for-each (lambda (w) (widget-set-layout! w (widget-layout w)))
            (cons notebook page-widgets))
  (tui-notebook-set-tab-position! notebook (if tabs-top? 'top 'bottom))
  (tui-notebook-set-boxed! notebook boxed?))

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (cond
                [(and (kbd-event? event) (eqv? (event-get-data event) #\q))
                 (enqueue-symbolic-action 'main-loop-break #f)
                 #t]
                [(and (kbd-event? event) (eqv? (event-get-data event) #\t))
                 (set! tabs-top? (not tabs-top?))
                 (relayout!)
                 #t]
                [(and (kbd-event? event) (eqv? (event-get-data event) #\b))
                 (set! boxed? (not boxed?))
                 (relayout!)
                 #t]
                [(symbolic-event? event)
                 (let ([data (event-get-data event)])
                   (case (car data)
                     [(list-menu-select)
                      (when (eq? (cadddr data) quests)
                        (tui-label-set-text!
                         quest-text
                         (format #f "~a\n\nThe quest log has no more to say yet."
                                 (caddr data))))]
                     [(button-press)
                      (tui-progress-bar-set-fraction!
                       volume (if (> (tui-progress-bar-fraction volume) 0.5) 0.2 0.8))]))
                 #f]
                [else #f]))
             #f)
 #f)

(main-loop amap)
(display "\x1b[?1003l")
(force-output)
(endwin)
