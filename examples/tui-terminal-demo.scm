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


;; A key click, as the chiptune generator makes it: rendered once into
;; a sample, and played as an effect, which is heard within about 25 ms.
(define (make-click!)
  (let ((t (make-tune)))
    (tune-note! t 0 0 #:freq 5000 #:attack 0.01 #:decay 0.001 #:sustain 0.01
                #:release 0.01 #:level 0.5 #:sustain-level 0.4)
    (tune-end! t)
    (sample-render! 'click t)))

(audio-open)
(make-click!)

;; Make a terminal widget
(define (finalize term)
  (enqueue-symbolic-action 'main-loop-detach term)
  (enqueue-symbolic-action 'main-loop-break term))

(define TT (tui-terminal-new 4 1 25 45 ceefax-text-1
			     #:completion-cb finalize))

;; Make an action map
(define amap (action-map-new '()))
(action-map-add-action! amap (tui-terminal-action-handler) TT)
(action-map-add-action! amap (audio-idle-handler) #f)

(define (sound-action-activate TT event state)
  (when (symbolic-event? event)
      (let ((c (event-get-data event)))
	(when (or (eqv? (car c) 'sound-terminal-glyph-new)
		  (eqv? (car c) 'sound-terminal-drawing-end))
              (effect-play! 'click #:volume 2)
              #f
              ))))

(action-map-add-action!
 amap
 (action-new "sound-terminal-glyph-new" #t '() sound-action-activate #f)
 TT)

(main-loop amap)

(endwin)
(audio-close)

(newline)
(newline)
(newline)
(newline)
(format #t "+++++++++++++++++++++++++++++++++++++++++++++++~%")
(format #t "USER CHOSE ~S~%" (tui-terminal-hotspot-cur TT))
(newline)


