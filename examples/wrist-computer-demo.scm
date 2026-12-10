;; A wrist-computer app built from the pip-tui widgets: five pages
;; chosen with the tabs at the top, a status line of progress bars and
;; a menubar at the bottom.
;;
;;   STATUS  the resident's condition, in a description menu, and a
;;           figure in a label
;;   ITEMS   an info menu of what the resident carries; Enter on an
;;           item asks, in a dialog, whether to use it
;;   LOG     an alphabetical list menu of log entries, each shown in a
;;           label when the cursor is on it
;;   RADIO   a list menu of stations, a signal meter that moves while a
;;           station plays, and buttons to change the volume.  The
;;           stations play chiptunes, with static as the radio is
;;           tuned, if there is a sound server
;;   NOTES   a one-line entry for a title and a text area for the note
;;
;; Click a tab, or press 1 to 5, to change the page, which clunks;
;; buttons blip under the pointer and click when pressed.  Tab and Shift-Tab
;; move the keyboard focus between the widgets of the page.
;;
;;   n  fill in the resident's name and number in a form
;;   q  quit
;;
;; Run it in a terminal of at least 80 columns and 24 lines.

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
             (pip-tui tui-menubar)
             (pip-tui tui-button)
             (pip-tui tui-dialog)
             (pip-tui tui-entry)
             (pip-tui tui-text-area)
             (pip-tui tui-form)
             (pip-tui tui-notebook)
             (pip-tui audio)
             (pip-tui radio))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))
;; Ask the terminal to report the pointer moving with no button held,
;; so that tabs and buttons light up on hover.
(display "\x1b[?1003h")
(force-output)

;; Sound, if there is a sound server: a clunk on each change of page,
;; a blip as the pointer comes over a button and a click as one is
;; pressed, and static whenever the radio is tuned.
(audio-open)
(tabclick-attach!)
(buttonhover-attach!)
(buttonclick-attach!)
;; Without the audio extension the built-in static has no known length.
(when (audio-available?)
  (radio-set-static! #t))

;;; The state of the resident.

(define resident-name "Unregistered")
(define resident-number 54)
(define hp 72)
(define max-hp 115)
(define ap 64)
(define max-ap 80)
(define level 7)
(define xp 0.35)

;;; Layout.  From the top: the tab bar, the page, the status line and
;;; the menubar.

(define tab-height (tui-notebook-bar-height #t))
(define menubar-height 3)

(define (page-area lines cols)
  (list tab-height 0 (- lines tab-height 1 menubar-height) cols))

;; A layout for a page widget, from a procedure of the page area.
(define (in-page proc)
  (lambda (lines cols)
    (apply proc (page-area lines cols))))

(define (half w) (quotient w 2))

(define framed
  (list #:border-type 'border-light
        #:horizontal-padding 1
        #:border-color COLOR_INDEX_PIPGREEN4
        #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1))

;;; STATUS

(define (condition-entries)
  `(("Name" . ,resident-name)
    ("Number" . ,(number->string resident-number))
    ("Health" . ,(format #f "~a/~a" hp max-hp))
    ("Action points" . ,(format #f "~a/~a" ap max-ap))
    ("Radiation" . "12 rads")
    ("Hunger" . "Peckish")
    ("Thirst" . "Quenched")
    ("Fatigue" . "Rested")
    ("Scrip" "312" #:disabled #t)))

(define condition
  (apply tui-description-menu-new 0 0 1 1 (condition-entries)
         #:layout (in-page (lambda (y x h w)
                             (list (+ y 1) (+ x 1) (- h 2) (half w))))
         framed))

(define figure
  (tui-label-new 0 0 1 1
                 #:text "     .---.\n    ( o o )\n     \\ - /\n   .-'---'-.\n  /|  [=]  |\\\n   |  ___  |\n   |_|   |_|\n   [_]   [_]"
                 #:layout (in-page (lambda (y x h w)
                                     (list (+ y 2) (+ x (half w) 6)
                                           (- h 4) (- w (half w) 8))))))

(define (refresh-condition!)
  (tui-list-menu-set-entries! condition (condition-entries)))

;;; ITEMS

(define items
  (apply tui-info-menu-new 0 0 1 1
         '(("Med-kit" . "Restores 30 health.  Sealed in foil, and only a little past its date.")
           ("Ration bar" . "Restores 10 action points.  Tastes of cardboard and optimism.")
           ("Water flask" . "Clean water from the shelter's own purifier.")
           ("Geiger counter" . "Clicks faster near radiation.  It has never been calibrated.")
           ("Fuse, 30 amp" . "A spare for the shelter's lighting.")
           ("Broken radio" "Missing its tuning knob." #:disabled #t))
         #:layout (in-page (lambda (y x h w) (list (+ y 1) (+ x 1) (- h 2) (- w 2))))
         framed))

(define use-dialog
  (tui-dialog-new 0 0 1 1 ""
                  #:buttons '("Use" "Keep")
                  #:layout (tui-dialog-centered 7 40)
                  #:border-type 'border-double
                  #:horizontal-padding 2))
(widget-hide! use-dialog)

(define message-dialog
  (tui-dialog-new 0 0 1 1 ""
                  #:buttons '("OK")
                  #:layout (tui-dialog-centered 7 44)
                  #:border-type 'border-light
                  #:horizontal-padding 2))
(widget-hide! message-dialog)

;;; LOG

(define log-texts
  '(("Day 1" . "The shelter door opened for the first time in two hundred years.  The air outside smells of rust and rain.")
    ("The water purifier" . "The purifier needs a new filter.  The warden says the last spare went to the hydroponics deck.")
    ("A signal" . "A faint broadcast repeats every hour on the old emergency band.  Nobody knows who is sending it.")
    ("Inventory" . "Supplies for thirty days, if nobody eats the ration bars.")
    ("Locked door" . "The door at the end of the east corridor will not open.  Its terminal asks for a password.")))

(define log-menu
  (apply tui-alphabetical-list-menu-new 0 0 1 1 (map car log-texts)
         #:layout (in-page (lambda (y x h w)
                             (list (+ y 1) (+ x 1) (- h 2) (- (half w) 1))))
         framed))

(define log-text
  (tui-label-new 0 0 1 1
                 #:text "Choose an entry."
                 #:layout (in-page (lambda (y x h w)
                                     (list (+ y 2) (+ x (half w) 2)
                                           (- h 4) (- w (half w) 4))))))

(define (show-log-entry! label)
  (tui-label-set-text! log-text
                       (string-append label "\n\n"
                                      (or (assoc-ref log-texts label) ""))))

;;; RADIO

;; Each station plays one short chiptune, round and round.  A note is
;; (PITCH BEATS), with PITCH #f for a rest.
(define* (melody notes #:key (beat 0.25) (voice 0) (wave 'square) (duty 0.5)
                 (level 0.6))
  (let ([t (make-tune)])
    (let loop ([notes notes] [at 0])
      (if (null? notes)
          (begin (tune-end! t at) t)
          (let ([pitch (car (car notes))]
                [len (* beat (cadr (car notes)))])
            (when pitch
              (tune-note! t voice at #:pitch pitch #:wave wave #:duty duty
                          #:level level #:attack 0.01 #:decay 0.05
                          #:sustain (max 0 (- len 0.12)) #:release 0.05))
            (loop (cdr notes) (+ at len)))))))

(define radio-stations
  `(("Shelter 54 Announcements"
     . ,(make-station "Shelter 54 Announcements"
                      (list (melody '((c5 1) (e5 1) (g5 1) (c6 3) (#f 10))
                                    #:wave 'sine))
                      #:mode 'live))
    ("Classical Hour"
     . ,(make-station "Classical Hour"
                      (list (melody '((c4 1) (e4 1) (g4 1) (c5 1) (g4 1) (e4 1)
                                      (f4 1) (a4 1) (c5 1) (f5 1) (c5 1) (a4 1)
                                      (g4 1) (b4 1) (d5 1) (g5 1) (d5 1) (b4 1)
                                      (c5 3) (#f 3))
                                    #:wave 'sine #:beat 0.2))))
    ("Emergency Band"
     ;; S O S in Morse, at 1 kHz.
     . ,(make-station "Emergency Band"
                      (list (melody '((b5 1) (#f 1) (b5 1) (#f 1) (b5 1) (#f 3)
                                      (b5 3) (#f 1) (b5 3) (#f 1) (b5 3) (#f 3)
                                      (b5 1) (#f 1) (b5 1) (#f 1) (b5 1) (#f 7))
                                    #:beat 0.1 #:duty 0.25 #:level 0.4))
                      #:mode 'live))))

(define stations
  (apply tui-list-menu-new 0 0 1 1
         '("Shelter 54 Announcements" "Classical Hour" "Emergency Band"
           ("Military Frequency" #:disabled #t))
         #:layout (in-page (lambda (y x h w)
                             (list (+ y 1) (+ x 1) 8 (- (half w) 1))))
         framed))

(define now-playing
  (tui-label-new 0 0 1 1
                 #:text "Choose a station."
                 #:layout (in-page (lambda (y x h w)
                                     (list (+ y 10) (+ x 2) 2 (- (half w) 3))))))

(define signal
  (tui-progress-bar-new 0 0 1 1 #:text "SIGNAL" #:fraction 0
                        #:layout (in-page (lambda (y x h w)
                                            (list (+ y 2) (+ x (half w) 2)
                                                  1 (- w (half w) 4))))))

(define volume
  (tui-progress-bar-new 0 0 1 1 #:text "VOLUME" #:fraction 0.5
                        #:layout (in-page (lambda (y x h w)
                                            (list (+ y 4) (+ x (half w) 2)
                                                  1 (- w (half w) 4))))))

(define quieter
  (apply tui-button-new 0 0 1 1 "Quieter"
         #:layout (in-page (lambda (y x h w)
                             (list (+ y 6) (+ x (half w) 2) 3 15)))
         framed))

(define louder
  (apply tui-button-new 0 0 1 1 "Louder"
         #:layout (in-page (lambda (y x h w)
                             (list (+ y 6) (+ x (half w) 18) 3 14)))
         framed))

(define playing? #f)

;;; NOTES

(define note-title
  (tui-entry-new 0 0 1 1
                 #:prompt "Title: "
                 #:max-length 40
                 #:layout (in-page (lambda (y x h w) (list (+ y 1) (+ x 2) 1 (- w 4))))))

(define note-text
  (apply tui-text-area-new 0 0 1 1
         #:text ""
         #:buttons '("Save" "Clear")
         #:layout (in-page (lambda (y x h w) (list (+ y 3) (+ x 1) (- h 4) (- w 2))))
         framed))

;;; The notebook, the status line and the menubar.

(define notebook
  (tui-notebook-new 0 0 1 1
                    (list (list "STATUS" condition figure)
                          (list "ITEMS" items)
                          (list "LOG" log-menu log-text)
                          (list "RADIO" stations now-playing signal volume quieter louder)
                          (list "NOTES" note-title note-text))
                    #:tab-position 'top
                    #:layout (lambda (lines cols) (list 0 0 tab-height cols))
                    #:line-color COLOR_INDEX_PIPGREEN4))

;; The status line: health, level and action points, each a third of
;; the width.
(define (status-layout i)
  (lambda (lines cols)
    (let ([w (quotient cols 3)])
      (list (- lines menubar-height 1) (+ 1 (* i w)) 1 (- w 2)))))

(define hp-bar (tui-progress-bar-new 0 0 1 1 #:layout (status-layout 0)))
(define level-bar (tui-progress-bar-new 0 0 1 1 #:layout (status-layout 1)))
(define ap-bar (tui-progress-bar-new 0 0 1 1 #:layout (status-layout 2)))

(define (refresh-status!)
  (tui-progress-bar-set-text! hp-bar (format #f "HP ~a/~a" hp max-hp))
  (tui-progress-bar-set-fraction! hp-bar (/ hp max-hp))
  (tui-progress-bar-set-text! level-bar (format #f "LEVEL ~a" level))
  (tui-progress-bar-set-fraction! level-bar xp)
  (tui-progress-bar-set-text! ap-bar (format #f "AP ~a/~a" ap max-ap))
  (tui-progress-bar-set-fraction! ap-bar (/ ap max-ap)))
(refresh-status!)

(define menubar
  (tui-menubar-new 0 0 1 1
                   #:layout (lambda (lines cols)
                              (list (- lines menubar-height) 0 menubar-height cols))
                   #:border-type 'border-light
                   #:border-color COLOR_INDEX_PIPGREEN4
                   #:horizontal-alignment 'center
                   #:key-label-alist '((#\n . "NAME") (#\q . "QUIT"))))

;;; Events.

(define page-widgets
  (list condition figure items log-menu log-text
        stations now-playing signal volume quieter louder
        note-title note-text))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          (append page-widgets
                  (list hp-bar level-bar ap-bar menubar use-dialog message-dialog)))
(for-each (lambda (w) (action-map-add-focusable! amap w))
          (list condition items log-menu stations quieter louder note-title note-text))
(tui-notebook-attach! notebook amap)

(define (tell! text)
  (tui-dialog-set-text! message-dialog text)
  (tui-dialog-open! message-dialog amap))

;; The item that the use dialog is asking about.
(define pending-item #f)

(define (use-item! label)
  (cond
   [(string=? label "Med-kit")
    (set! hp (min max-hp (+ hp 30)))
    (tui-list-menu-remove! items label)]
   [(string=? label "Ration bar")
    (set! ap (min max-ap (+ ap 10)))
    (tui-list-menu-remove! items label)]
   [(string=? label "Water flask")
    (set! xp (min 1 (+ xp 0.05)))])
  (refresh-status!)
  (refresh-condition!))

(define (register!)
  ;; The form takes over the keyboard until it is submitted or
  ;; cancelled, then gives it back.
  (let ([answers (tui-form-run
                  `((name "Name" 20 #:default ,(if (string=? resident-name "Unregistered")
                                                   "" resident-name))
                    (number "Number" 3 #:default ,(number->string resident-number)
                            #:type (TYPE_INTEGER 0 1 999)))
                  #:title "Registration")])
    (when answers
      (let ([name (assq-ref answers 'name)])
        (unless (string-null? name)
          (set! resident-name name)))
      (set! resident-number (string->number (assq-ref answers 'number)))
      (refresh-condition!)
      (tell! (format #f "Welcome, ~a of Shelter ~a." resident-name resident-number)))))

;; The radio's signal meter moves about while a station plays.
(define last-tick 0)
(define (tick!)
  (let ([now (get-internal-real-time)])
    (when (and playing?
               (> (- now last-tick) (quotient internal-time-units-per-second 8)))
      (set! last-tick now)
      (tui-progress-bar-set-fraction!
       signal (max 0 (min 1 (+ (tui-progress-bar-fraction signal)
                               (- (random 0.3) 0.15)
                               (* 0.1 (- 0.7 (tui-progress-bar-fraction signal))))))))))

(define (change-volume! delta)
  (tui-progress-bar-set-fraction!
   volume (max 0 (min 1 (+ (tui-progress-bar-fraction volume) delta))))
  ;; The meter's middle is the music at its own level.
  (music-volume! (* 2 (tui-progress-bar-fraction volume))))

(action-map-add-action!
 amap
 (action-new "wrist-computer" #t #f
             (lambda (target event state)
               (cond
                [(idle-event? event)
                 (tick!)
                 #f]
                [(symbolic-event? event)
                 (let ([data (event-get-data event)])
                   (case (car data)
                     [(menubar-keypress)
                      (case (cadr data)
                        [(#\q) (enqueue-symbolic-action 'main-loop-break #f)]
                        [(#\n) (register!)])]
                     [(list-menu-select)
                      (let ([label (caddr data)]
                            [menu (cadddr data)])
                        (cond
                         [(eq? menu items)
                          (set! pending-item label)
                          (tui-dialog-set-text! use-dialog
                                                (format #f "Use the ~a?" label))
                          (tui-dialog-open! use-dialog amap)]
                         [(eq? menu stations)
                          (set! playing? #t)
                          (let ([station (assoc-ref radio-stations label)])
                            (when station (radio-tune! station)))
                          (tui-label-set-text! now-playing
                                               (string-append "Playing: " label))]))]
                     [(list-menu-change)
                      (when (eq? (cadddr data) log-menu)
                        (show-log-entry! (caddr data)))]
                     [(dialog-close)
                      (when (and (eq? (cadddr data) use-dialog)
                                 (eqv? (cadr data) 0)
                                 pending-item)
                        (use-item! pending-item))
                      (set! pending-item #f)]
                     [(button-press)
                      (cond
                       [(eq? (caddr data) quieter) (change-volume! -0.1)]
                       [(eq? (caddr data) louder) (change-volume! 0.1)])]
                     [(entry-submit)
                      (action-map-set-focus! amap note-text)]
                     [(text-area-submit)
                      (let ([title (tui-entry-text note-title)]
                            [lines (length (tui-text-area-lines note-text))])
                        (tell! (format #f "Saved the note ~s, of ~a line~a."
                                       (if (string-null? title) "Untitled" title)
                                       lines (if (= lines 1) "" "s"))))]
                     [(text-area-cancel)
                      (tui-text-area-set-text! note-text "")
                      (tui-entry-set-text! note-title "")]))
                 #f]
                [else #f]))
             #f)
 #f)

(action-map-add-action! amap (audio-idle-handler) #f)
(show-log-entry! (tui-list-menu-current-label log-menu))
(main-loop amap)
(radio-off!)
(tabclick-detach!)
(buttonhover-detach!)
(buttonclick-detach!)
(audio-close)
(display "\x1b[?1003l")
(force-output)
(endwin)
