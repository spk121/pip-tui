(use-modules
 (rnrs bytevectors)
 (ncurses curses)
 (ncurses panel)
 (pip-tui time)
 (pip-tui pip-color-names)
 (pip-tui pip-colors)
 (pip-tui string-lib)
 (pip-tui tui-terminal)
 (pip-tui action)
 (pip-tui action-map)
 (pip-tui event)
 (pip-tui tui-action)
 (pip-tui audio)
 )

(include "sample-text.scm")

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(keypad! mainwin #t)
(nodelay! mainwin #t)
(noecho!)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))


;; A disk drive grinds as typing starts, and each character typed
;; ticks, if there is a sound server.
(audio-open)
(typeclick-attach!)
(drivegrind-attach!)

;; Make a terminal widget
(define (finalize term)
  (enqueue-symbolic-action 'main-loop-detach term)
  (enqueue-symbolic-action 'main-loop-break term))

(define TT (tui-terminal-new 4 1 25 45 wavelength-text
			     #:completion-cb finalize))

;; Make an action map
(define amap (action-map-new '()))
(action-map-add-action! amap (tui-terminal-action-handler) TT)
(action-map-add-action! amap (audio-idle-handler) #f)

(main-loop amap)

(endwin)
(typeclick-detach!)
(drivegrind-detach!)
(audio-close)

(newline)
(newline)
(newline)
(newline)
(format #t "+++++++++++++++++++++++++++++++++++++++++++++++~%")
(format #t "USER CHOSE ~S~%" (tui-terminal-hotspot-cur TT))
(newline)


