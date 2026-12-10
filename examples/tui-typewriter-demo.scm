;; A terminal that types its text a character at a time, with the
;; sound of a disk drive as it starts and a tick for each character,
;; if there is a sound server.
;;
;; While it types, any key shows the rest at once.  When it has
;; finished, 1, 2 and 3 type an entry of the log and q quits.

(use-modules (ncurses curses)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-action)
             (pip-tui tui-widget)
             (pip-tui tui-typewriter)
             (pip-tui audio))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)

(audio-open)
(typeclick-attach!)
(drivegrind-attach!)

(define greeting
  "PIP-TUI UNIFIED TERMINAL PROTOCOL V2.1
COPYRIGHT 2075 PIP-TUI SYSTEMS
- SERVER 6 -

Welcome, Supervisor. Three log entries are waiting for you. The text \
of each is wrapped at word boundaries before it is typed, so a long \
word never starts at the end of one line and jumps to the next.

[1] Water purifier status
[2] Supply requisition
[3] Personal log

> ")

(define entries
  '((#\1 . "WATER PURIFIER STATUS\n\nThe purification unit reports nominal \
flow. The spare filter remains in storage on level 3. Replacement is \
not expected to be needed for another 150 years.\n\n> ")
    (#\2 . "SUPPLY REQUISITION\n\n12 crates of preserved cakes, 4 cases \
of purified water, 1 replacement vacuum tube for the radio room. \
Status: pending approval.\n\n> ")
    (#\3 . "PERSONAL LOG\n\nThe hum of the reactor is the only sound \
on the lower levels at night. Some of the residents say they find it \
calming. I do not.\n\n> ")))

(define terminal
  (tui-typewriter-new 0 0 1 1
                      #:text greeting
                      #:rate 60
                      #:cursor #\█
                      #:border-type 'border-light
                      #:horizontal-padding 1
                      #:border-color COLOR_INDEX_PIPGREEN4
                      #:layout (lambda (lines cols) (list 0 0 lines cols))))

(define amap (action-map-new '()))
(action-map-add-action! amap (widget-action-handler) terminal)

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (when (kbd-event? event)
                 (let ([c (event-get-data event)])
                   (cond
                    [(not (tui-typewriter-done? terminal))
                     (tui-typewriter-finish! terminal)]
                    [(assv c entries)
                     => (lambda (entry)
                          (tui-typewriter-add-text!
                           terminal (string c #\newline #\newline))
                          (tui-typewriter-add-text! terminal (cdr entry)))]
                    [(eqv? c #\q)
                     (enqueue-symbolic-action 'main-loop-break #f)])))
               #f)
             #f)
 #f)

(main-loop amap)
(typeclick-detach!)
(drivegrind-detach!)
(audio-close)
(endwin)
