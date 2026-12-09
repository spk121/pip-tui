;; Two list menus, a label and a menubar.  Tab and Shift-Tab move the
;; keyboard focus between the menus, as does clicking one.  The
;; focused menu gets the arrow keys, Page Up and Down, Home, End and
;; Enter; Left and Right scroll its long entries sideways.  The
;; menubar's keys act on the focused menu:
;;
;;   a  add an entry at the end    r  remove the current entry
;;   d  disable the current entry  e  enable every entry
;;   q  quit
;;
;; The right-hand menu keeps its entries in alphabetical order, so
;; entries added to it go in their place.  The label shows the last
;; entry chosen.

(use-modules (ncurses curses)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-action)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             (pip-tui tui-list-menu)
             (pip-tui tui-menubar))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))

(define aid
  (tui-list-menu-new 0 0 1 1
                     '("Stimpak" "RadAway" ("Rad-X" #:disabled #t)
                       "Buffout" ("Jet" #:data jet) ("Psycho" #:disabled #t)
                       "Mentats" "Med-X" "Nuka-Cola Quantum, ice cold, from the vending machine"
                       "Purified Water" "Dirty Water" "Iguana on a Stick"
                       "Fancy Lads Snack Cakes" "Sugar Bombs" "Cram")
                     #:layout (lambda (lines cols)
                                (list 0 0 (- lines 4) (quotient cols 2)))
                     #:border-type 'border-light
                     #:horizontal-padding 1
                     #:border-color COLOR_INDEX_PIPGREEN4
                     #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))

(define quests
  (tui-alphabetical-list-menu-new 0 0 1 1
                     '("Out of the Fire" "Reunions" "Dangerous Minds"
                       ("The Molecular Level" #:disabled #t) "Nuclear Family")
                     #:layout (lambda (lines cols)
                                (list 1 (+ 1 (quotient cols 2))
                                      (- lines 6) (- cols (quotient cols 2) 2)))
                     #:unfocused-highlight-color COLOR_INDEX_PIPGREEN4))

(define status
  (tui-label-new 0 0 1 1
                 #:text "Nothing chosen yet."
                 #:layout (lambda (lines cols) (list (- lines 4) 0 1 cols))))

(define menubar
  (tui-menubar-new 0 0 1 1
                   #:layout (lambda (lines cols) (list (- lines 3) 0 3 cols))
                   #:border-type 'border-light
                   #:horizontal-alignment 'center
                   #:key-label-alist '((#\a . "ADD") (#\r . "REMOVE")
                                       (#\d . "DISABLE") (#\e . "ENABLE ALL")
                                       (#\q . "QUIT"))))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          (list aid quests status menubar))
(action-map-add-focusable! amap aid)
(action-map-add-focusable! amap quests)

(define added 0)

(define (on-symbolic event)
  (let* ([data (event-get-data event)]
         [menu (action-map-get-focus amap)])
    (case (car data)
      [(list-menu-select)
       (tui-label-set-text! status
                            (format #f "Chose ~s (entry ~a)" (caddr data) (cadr data)))]
      [(menubar-keypress)
       (case (cadr data)
         [(#\q) (enqueue-symbolic-action 'main-loop-break #f)]
         [(#\a)
          (set! added (1+ added))
          (tui-list-menu-append! menu (format #f "New entry ~a" added))]
         [(#\r)
          (when (tui-list-menu-current menu)
            (tui-list-menu-remove! menu (tui-list-menu-current menu)))]
         [(#\d)
          (when (tui-list-menu-current menu)
            (tui-list-menu-disable! menu (tui-list-menu-current menu)))]
         [(#\e)
          (for-each (lambda (i) (tui-list-menu-enable! menu i))
                    (iota (tui-list-menu-length menu)))])])
    #f))

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (and (symbolic-event? event) (on-symbolic event)))
             #f)
 #f)

(main-loop amap)
(endwin)
(format #t "Last: ~a~%" (tui-label-text status))
