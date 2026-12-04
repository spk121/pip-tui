;; A terminal widget that clicks as each character appears.  Needs a
;; running PulseAudio (or PipeWire's PulseAudio) server to be heard;
;; without one it runs silently.

(use-modules
 (ncurses curses)
 (ncurses panel)
 (pip-tui pip-color-names)
 (pip-tui pip-colors)
 (pip-tui tui-terminal)
 (pip-tui action)
 (pip-tui action-map)
 (pip-tui event)
 (pip-tui tui-action)
 (pip-tui pulseaudio))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(keypad! mainwin #t)
(nodelay! mainwin #t)
(noecho!)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))

(define (finalize term)
  (enqueue-symbolic-action 'main-loop-detach term)
  (enqueue-symbolic-action 'main-loop-break term))

(define TT (tui-terminal-new 4 1 10 45
			     "HELLO! Each character makes a click. [OK]"
			     #:completion-cb finalize))

(define amap (action-map-new '()))
(action-map-add-action! amap (tui-terminal-action-handler) TT)
(action-map-add-action! amap (pulseaudio-idle-handler) #f)

(define (click-action-activate TT event state)
  (when (symbolic-event? event)
    (let ((c (event-get-data event)))
      (when (eqv? (car c) 'sound-terminal-glyph-new)
	(simple-tone 0 0 (list 0.001 0.01 5000 0.5 0.4))
	#f))))

(action-map-add-action!
 amap
 (action-new "sound-terminal-glyph-new" #t '() click-action-activate #f)
 TT)

(main-loop amap)

(endwin)
(format #t "Audio state at exit: ~a~%" (audio-state))
