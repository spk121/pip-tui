;;; A tui-terminal types its text a character at a time, like the
;;; terminals of Fallout 4, then lets the user choose one of its links:
;;; text in [square brackets].

(define-module (pip-tui tui-terminal)
  #:use-module (srfi srfi-1)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui pip-color-names)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui data-lib)
  #:use-module (pip-tui time)
  #:use-module (pip-tui render-lib)
  #:use-module (pip-tui hotspot)
  #:use-module (pip-tui event)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui tui-typewriter)
  #:use-module (pip-tui typecheck)
  #:export (<tui-terminal>
            tui-terminal?
            tui-terminal-new
            tui-terminal-idle
            TERMINAL_MICROSECONDS_PER_TICK
            %set-hotspot-cur!
            tui-terminal-get-completion-cb
            tui-terminal-set-completion-cb!
            tui-terminal-action-handler
            tui-terminal-hotspot-cur))

;;; A tui-terminal is a tui-typewriter, so it types its text as one
;;; does: wrapped at word boundaries first, scrolling up as it types
;;; past the bottom, waiting while it is hidden, running
;;; typewriter-start-hook and typewriter-hook for the drive and the
;;; ticks of drivegrind-attach! and typeclick-attach!, and queueing
;;; (typewriter-done . TERMINAL) when it has typed everything.  Enter,
;;; or a click on it, shows the rest at once.
;;;
;;; Once all the text is shown, its [bracketed] links can be chosen:
;;; the first is selected, and drawn in reverse across the width of the
;;; terminal; Up and Down select another, scrolling the text to show
;;; it, and Enter, or a click on a link, chooses the one selected,
;;; calling the completion procedure with the terminal.

;;; Properties, in addition to those of <tui-typewriter>:
;;; text             a string, or a procedure of no arguments that
;;;                  returns one; the procedure is called again when
;;;                  the terminal is laid out, as when it is resized,
;;;                  and a new string is typed from the beginning
;;; draw-start-time  when typing starts, by (pip-tui time)'s now:
;;;                  default now.  A time in the past shows what would
;;;                  have been typed since, so 0 shows it all.
;;; state            'control to show all the text from the start
;;; completion-cb    a procedure called with the terminal when a link
;;;                  is chosen
;;; rate             as for a typewriter; 74 characters a second

(define TERMINAL_CHARACTERS_PER_SECOND 74) ; Fallout-4 like
(define TERMINAL_MICROSECONDS_PER_TICK
  (quotient 1000000 TERMINAL_CHARACTERS_PER_SECOND))

(define-class <tui-terminal> (<tui-typewriter>)
  (text-color #:init-keyword #:text-color #:init-value COLOR_INDEX_GREEN)
  (rate #:init-keyword #:rate #:init-value TERMINAL_CHARACTERS_PER_SECOND)
  ;; A procedure that gives the text, or #f.
  (source #:init-keyword #:source #:init-value #f)
  (hotspots #:init-value '())
  (hotspot-cur #:init-value 0)
  ;; The first line shown once all the text is.
  (view-top #:init-value #f)
  (draw-start-time #:init-keyword #:draw-start-time #:init-value #f)
  (completion-cb #:init-keyword #:completion-cb #:init-value #f))

(define (tui-terminal? x)
  (is-a? x <tui-terminal>))

(define (tui-terminal-new y x height width text . properties)
  "Create a terminal of HEIGHT lines and WIDTH columns with its top-left
corner at line Y, column X, showing TEXT, which is a string or a
procedure of no arguments that returns one.  PROPERTIES are keywords and
values: #:draw-start-time is when typing starts (default now), #:state
'control shows all the text at once, #:completion-cb is called with the
terminal when a link is chosen, and #:rate is in characters a second."
  (apply make <tui-terminal> #:y y #:x x #:height height #:width width
         #:text text properties))

(define (check-completion-cb who cb)
  (check-type who (lambda (f) (or (not f) (procedure? f))) cb "a procedure or #f"))

(define-method (initialize (TT <tui-terminal>) initargs)
  (check-type "tui-terminal-new" (lambda (t) (or (string? t) (procedure? t)))
              (get-keyword #:text initargs "") "a string or a procedure")
  (check-type "tui-terminal-new" (lambda (s) (memq s '(drawing control)))
              (get-keyword #:state initargs 'drawing) "drawing or control")
  (check-type "tui-terminal-new" (lambda (t) (or (not t) (real? t)))
              (get-keyword #:draw-start-time initargs #f) "#f or a time, a real number")
  (check-completion-cb "tui-terminal-new" (get-keyword #:completion-cb initargs #f))
  (let ([text (get-keyword #:text initargs "")])
    (next-method TT (if (procedure? text)
                        (append (list #:text (->string (text)) #:source text)
                                initargs)
                        initargs)))
  (let ([start (or (slot-ref TT 'draw-start-time)
                   (begin (slot-set! TT 'draw-start-time (now)) (now)))])
    (cond
     [(eq? (get-keyword #:state initargs 'drawing) 'control)
      (tui-typewriter-finish! TT)]
     [(< start (now))
      ;; Caught up with silently: that typing was not seen.
      (tui-typewriter-advance!
       TT (inexact->exact (floor (* (- (now) start) (tui-typewriter-rate TT))))
       #:silent #t)])))

(define-method (widget-prepare! (TT <tui-terminal>))
  (let ([source (slot-ref TT 'source)])
    (when source
      (let ([text (->string (source))])
        (unless (equal? text (tui-typewriter-text TT))
          ;; Typed from the beginning, wrapped as it is laid out below.
          (slot-set! TT 'text text)
          (slot-set! TT 'typed 0)
          (slot-set! TT 'wrap-width #f)))))
  (next-method)
  (slot-set! TT 'hotspots
             (hotspots-from-string-list (vector->list (tui-typewriter-lines TT))))
  (slot-set! TT 'hotspot-cur
             (min (slot-ref TT 'hotspot-cur) (max 0 (1- (length (slot-ref TT 'hotspots))))))
  (slot-set! TT 'view-top #f))

(define (tui-terminal-get-completion-cb TT)
  (slot-ref TT 'completion-cb))

(define (tui-terminal-set-completion-cb! TT func)
  (check-completion-cb "tui-terminal-set-completion-cb!" func)
  (slot-set! TT 'completion-cb func))

(define (tui-terminal-hotspot-cur TT)
  "Return the index of the selected link."
  (slot-ref TT 'hotspot-cur))

(define (current-hotspot TT)
  (let ([spots (slot-ref TT 'hotspots)]
        [i (slot-ref TT 'hotspot-cur)])
    (and (< -1 i (length spots)) (list-ref spots i))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Scrolling to the selected link

(define (content-height TT)
  (coords-get-height (widget-content-coords TT)))

(define (bottom-view TT height)
  (max 0 (- (vector-length (tui-typewriter-lines TT)) height)))

(define-method (tui-typewriter-first-line (TT <tui-terminal>) height)
  (if (tui-typewriter-done? TT)
      (or (slot-ref TT 'view-top) (bottom-view TT height))
      (next-method)))

(define (show-hotspot! TT)
  ;; Scroll so that the selected link is shown, from its first line if
  ;; it is too tall to show all of it.
  (let ([spot (current-hotspot TT)]
        [height (content-height TT)])
    (when (and spot (positive? height))
      (let* ([top (or (slot-ref TT 'view-top) (bottom-view TT height))]
             [y0 (hotspot-get-start-y spot)]
             [y1 (min (hotspot-get-end-y spot) (+ y0 height -1))]
             [top (cond
                   [(< y0 top) y0]
                   [(> y1 (+ top height -1)) (- y1 height -1)]
                   [else top])])
        (slot-set! TT 'view-top top)))))

(define (%set-hotspot-cur! TT i)
  "Select the link I of the terminal TT, and scroll to show it."
  (slot-set! TT 'hotspot-cur i)
  (show-hotspot! TT))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define-method (widget-draw (TT <tui-terminal>) coords)
  ;; When it has typed everything, it scrolls to the selected link.
  (when (and (tui-typewriter-done? TT) (not (slot-ref TT 'view-top)))
    (show-hotspot! TT))
  (next-method)
  (let ([spot (and (tui-typewriter-done? TT) (current-hotspot TT))])
    (when spot
      ;; The selected link is drawn in reverse, across the width.
      (do ([i (hotspot-get-start-y spot) (1+ i)]) ((> i (hotspot-get-end-y spot)))
        (let ([row (tui-typewriter-line-row TT i)])
          (when row
            (render-highlight (widget-panel TT) row 0 row 0
                              #:coords-list coords
                              #:hotspot-attr (widget-attributes TT)
                              #:hotspot-fg-color (widget-bg-color TT)
                              #:hotspot-bg-color (widget-text-color TT)
                              #:full-width #t)))))))

(define (tui-terminal-idle TT)
  "Draw the terminal again.  Typing is done by idle events given to
widget-handle-event."
  (widget-render! TT))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events

(define (choose! TT)
  (widget-render! TT)
  (when (procedure? (slot-ref TT 'completion-cb))
    ((slot-ref TT 'completion-cb) TT))
  #t)

(define (finish! TT)
  (tui-typewriter-finish! TT)
  (%set-hotspot-cur! TT 0)
  (widget-render! TT)
  #t)

(define (enter? c)
  (or (eqv? c KEY_ENTER) (eqv? c #\newline)))

(define (handle-key TT c)
  (let ([done (tui-typewriter-done? TT)])
    (cond
     [(not done) (and (enter? c) (finish! TT))]
     [(eqv? c KEY_UP)
      (%set-hotspot-cur! TT (max 0 (1- (slot-ref TT 'hotspot-cur))))
      (widget-render! TT)
      #t]
     [(eqv? c KEY_DOWN)
      (%set-hotspot-cur! TT (min (max 0 (1- (length (slot-ref TT 'hotspots))))
                                 (1+ (slot-ref TT 'hotspot-cur))))
      (widget-render! TT)
      #t]
     [(enter? c) (choose! TT)]
     [else #f])))

(define (hotspot-at TT y x)
  ;; The index of the link at row Y, column X of the content area.
  (let ([content (widget-content-coords TT)])
    (and (< -1 y (coords-get-height content))
         (< -1 x (coords-get-width content))
         (let ([line (tui-typewriter-row-line TT y)])
           (and line
                (let ([x (- x (tui-typewriter-line-indent TT line))])
                  (list-index (lambda (hs) (in-hotspot? hs line x))
                              (slot-ref TT 'hotspots))))))))

(define (handle-mouse TT m)
  (let ([pressed (or (eqv? BUTTON1_PRESSED (fifth m))
                     (eqv? BUTTON1_CLICKED (fifth m)))]
        [pos (mouse-trafo (widget-panel TT) (third m) (second m) #f)])
    (cond
     [(not (and pressed pos)) #f]
     [(not (tui-typewriter-done? TT)) (finish! TT)]
     [else
      ;; Links are placed in the text, which starts inside the border
      ;; and padding; a click beside a link that wraps is not on it.
      (let* ([content (widget-content-coords TT)]
             [spot (hotspot-at TT
                               (- (car pos) (coords-get-start-y content))
                               (- (cadr pos) (coords-get-start-x content)))])
        (and spot
             (begin
               (%set-hotspot-cur! TT spot)
               (choose! TT))))])))

(define-method (widget-handle-event (TT <tui-terminal>) event)
  (cond
   [(idle-event? event)
    ;; Nothing is typed before the start time.
    (if (< (now) (slot-ref TT 'draw-start-time))
        #f
        (next-method))]
   [(mouse-event? event) (handle-mouse TT (event-get-data event))]
   [(kbd-event? event) (handle-key TT (event-get-data event))]
   [else (next-method)]))

(define tui-terminal-action-handler widget-action-handler)
