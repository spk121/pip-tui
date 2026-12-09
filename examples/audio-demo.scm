;; A terminal widget that clicks as each character appears, through
;; the audio engine of (pip-tui audio).  Needs a running PulseAudio (or
;; PipeWire's PulseAudio) server to be heard; without one it runs
;; silently.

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
 (pip-tui audio))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(keypad! mainwin #t)
(nodelay! mainwin #t)
(noecho!)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))

;; A key click, as the chiptune generator makes it: rendered once into
;; a sample, and played as an effect, which is heard within about 25 ms.
(define (make-click!)
  (let ((t (make-tune)))
    (tune-note! t 0 0 #:freq 5000 #:attack 0.01 #:decay 0.001 #:sustain 0.01
                #:release 0.01 #:level 0.5 #:sustain-level 0.4)
    (tune-end! t)
    (sample-render! 'click t)))

(define audio (audio-open))
(make-click!)

(define (finalize term)
  (enqueue-symbolic-action 'main-loop-detach term)
  (enqueue-symbolic-action 'main-loop-break term))

(define TT (tui-terminal-new 4 1 10 45
			     "HELLO! Each character makes a click. [OK]"
			     #:completion-cb finalize))

(define amap (action-map-new '()))
(action-map-add-action! amap (tui-terminal-action-handler) TT)
(action-map-add-action! amap (audio-idle-handler) #f)

(define (click-action-activate TT event state)
  (when (symbolic-event? event)
    (let ((c (event-get-data event)))
      (when (eqv? (car c) 'sound-terminal-glyph-new)
	(effect-play! 'click #:volume 2)
	#f))))

(action-map-add-action!
 amap
 (action-new "sound-terminal-glyph-new" #t '() click-action-activate #f)
 TT)

(main-loop amap)

(endwin)
(audio-close)
(format #t "audio-open said: ~s~%" audio)
