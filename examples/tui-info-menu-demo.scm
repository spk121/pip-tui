;; A description menu and an info menu.  The description menu on the
;; left has one-line values; the info menu on the right word-wraps its
;; long values, so its entries take different numbers of lines.  Tab
;; and Shift-Tab, or a click, move the focus between them.  Up and
;; Down scroll through an entry taller than the menu before moving on.
;; Q quits.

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

(define stats
  (tui-description-menu-new
   0 0 1 1
   '(("Strength" . "5") ("Resilience" . "7") ("Toughness" . "4")
     ("Presence" . "6") ("Intelligence" . "9") ("Finesse" . "5")
     ("Grit" . "3") ("Hit points" . "345/368") ("Action points" . "110/110")
     ("Scrip" "1,024" #:disabled #t))
   #:layout (lambda (lines cols) (list 0 0 (- lines 4) (quotient cols 3)))
   #:border-type 'border-light
   #:horizontal-padding 1
   #:value-alignment 'right
   #:border-color COLOR_INDEX_PIPGREEN4
   #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))

(define aid
  (tui-info-menu-new
   0 0 1 1
   '(("Syrette" . "Restores a small amount of health over time.  The most common medicine in the wasteland.")
     ("RadFlush" . "Flushes radiation from the body.")
     ("Iodex" . "Raises radiation resistance for a few minutes.")
     ("Joy" . "")
     ("Mindrex" . "Raises Intelligence and Resilience for a while.  There is some risk of addiction, and of a bad headache afterwards, and the effect is not as strong as the advertisements say.")
     ("Dolax" . "A painkiller.  Raises damage resistance.")
     ("Purified Water" . "Wet, and free of radiation.")
     ("Fizz-Cola" . "The most popular soft drink before the war.  Slightly radioactive."))
   #:layout (lambda (lines cols)
              (list 0 (quotient cols 3) (- lines 4) (- cols (quotient cols 3))))
   #:alphabetical? #t
   #:border-type 'border-light
   #:horizontal-padding 1
   #:border-color COLOR_INDEX_PIPGREEN4
   #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))

(define status
  (tui-label-new 0 0 1 1
                 #:text "Nothing chosen yet."
                 #:layout (lambda (lines cols) (list (- lines 4) 0 1 cols))))

(define menubar
  (tui-menubar-new 0 0 1 1
                   #:layout (lambda (lines cols) (list (- lines 3) 0 3 cols))
                   #:border-type 'border-light
                   #:horizontal-alignment 'center
                   #:key-label-alist '((#\q . "QUIT"))))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          (list stats aid status menubar))
(action-map-add-focusable! amap stats)
(action-map-add-focusable! amap aid)

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (when (symbolic-event? event)
                 (let ([data (event-get-data event)])
                   (case (car data)
                     [(list-menu-select)
                      (let ([menu (cadddr data)] [key (caddr data)])
                        (tui-label-set-text!
                         status
                         (format #f "Chose ~a: ~a" key
                                 (or (tui-list-menu-value menu key) ""))))]
                     [(menubar-keypress)
                      (when (eqv? (cadr data) #\q)
                        (enqueue-symbolic-action 'main-loop-break #f))])))
               #f)
             #f)
 #f)

(main-loop amap)
(endwin)
(format #t "Last: ~a~%" (tui-label-text status))
