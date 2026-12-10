;;; (pip-tui tui-button) -- a button that the user can press

;;; A tui-button shows a label, such as "[ OK ]", and is pressed with
;;; the keyboard or the mouse:
;;;
;;;   Enter, Space      press the button, while it has the focus
;;;   mouse click       press the button
;;;
;;; The button is highlighted, drawn in reverse, while it has the
;;; keyboard focus or the mouse pointer is over it.  The pointer is
;;; seen only if the program asks for mouse movement, with
;;; (mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION)), and the
;;; terminal reports it.
;;;
;;; When pressed, the button sends the symbolic action
;;;   (button-press LABEL BUTTON)
;;;
;;; It also runs button-press-hook with the button when it is pressed,
;;; and button-hover-hook with the button when the pointer comes over
;;; it.  (pip-tui audio)'s buttonclick-attach! and buttonhover-attach!
;;; put sounds on them.
;;;
;;; To share the keyboard with other widgets, register the button with
;;; action-map-add-focusable!: it then gets keys only while it has the
;;; focus, and a click on it asks for the focus.

;;; Properties, in addition to those of <tui-widget>:
;;; label   a string
;;;
;;; The label is centred in the button by default.

(define-module (pip-tui tui-button)
  #:use-module (srfi srfi-1)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui typecheck)
  #:export (<tui-button>
            tui-button?
            tui-button-new
            tui-button-label
            tui-button-set-label!
            tui-button-hover?
            tui-button-press!
            button-press-hook
            button-hover-hook

            button-text
            button-text-width
            render-button
            mouse-press?))

(define-class <tui-button> (<tui-widget>)
  (label #:init-keyword #:label #:init-value "OK")
  (hover #:init-value #f)
  (horizontal-alignment #:init-keyword #:horizontal-alignment
                        #:init-value 'center)
  (vertical-alignment #:init-keyword #:vertical-alignment
                      #:init-value 'center))

(define (tui-button? x)
  (is-a? x <tui-button>))

(define (check-label who label)
  (check-type who string? label "a string"))

(define-method (initialize (B <tui-button>) initargs)
  (check-label "tui-button-new" (get-keyword #:label initargs "OK"))
  (next-method))

(define (tui-button-new y x height width label . properties)
  "Create a button of HEIGHT lines and WIDTH columns with its top-left
corner at line Y, column X, showing LABEL.  PROPERTIES are keywords and
values, such as #:border-type 'border-light."
  (apply make <tui-button> #:y y #:x x #:height height #:width width
         #:label label properties))

(define-widget-property label tui-button-label tui-button-set-label!
  check-label)

(define (tui-button-hover? B)
  "Return #t if the mouse pointer is over the button B."
  (slot-ref B 'hover))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing, shared with the dialog

(define (button-text label)
  "The text drawn for a button labelled LABEL, on one line: line breaks
and tabs become spaces, and other control characters are shown as
glyphs, so that they cannot move the cursor."
  (string-append "[ "
                 (string-replace-controls-and-pua
                  (string-map (lambda (c)
                                (if (char-set-contains? char-set:whitespace c)
                                    #\space
                                    c))
                              label))
                 " ]"))

(define (button-text-width label)
  (string-width (button-text label)))

(define* (render-button panel y x width label highlighted
                        #:key (attr A_NORMAL) fg-color bg-color)
  "Draw the button LABEL on line Y of PANEL, centred in the WIDTH cells
from column X, or ending with an ellipsis if it does not fit.  A HIGHLIGHTED button is drawn in reverse: in BG-COLOR
on FG-COLOR."
  (when (positive? width)
    (let* ([text (button-text label)]
           [text (if (> (string-width text) width)
                     (string-append (string-trim-right-to-width text (1- width)) "…")
                     text)]
           [left (quotient (- width (string-width text)) 2)]
           [cells (string-append (make-string left #\space) text
                                 (make-string (- width left (string-width text))
                                              #\space))])
      (attr-set! panel attr
                 (if highlighted
                     (color-indices-get-color-pair-index bg-color fg-color)
                     (color-indices-get-color-pair-index fg-color bg-color)))
      (addstr panel cells #:y y #:x x))))

(define-method (widget-draw (B <tui-button>) coords)
  (unless (coords-zero-area? coords)
    (let* ([h (coords-get-height coords)]
           [w (coords-get-width coords)]
           [tw (min w (button-text-width (slot-ref B 'label)))]
           [y (+ (coords-get-start-y coords)
                 (case (widget-vertical-alignment B)
                   [(top) 0]
                   [(bottom) (1- h)]
                   [else (quotient (1- h) 2)]))]
           [x (+ (coords-get-start-x coords)
                 (case (widget-horizontal-alignment B)
                   [(left) 0]
                   [(right) (- w tw)]
                   [else (quotient (- w tw) 2)]))])
      (render-button (widget-panel B) y x tw (slot-ref B 'label)
                     (or (widget-focused? B) (slot-ref B 'hover))
                     #:attr (widget-attributes B)
                     #:fg-color (widget-text-color B)
                     #:bg-color (widget-bg-color B)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events

(define button-press-hook (make-hook 1))
(define button-hover-hook (make-hook 1))

(define (tui-button-press! B)
  "Press the button B, as a click or Enter does."
  (run-hook button-press-hook B)
  (enqueue-symbolic-action 'button-press (list (slot-ref B 'label) B)))

(define (mouse-press? buttons)
  "Return true if the mouse event state BUTTONS is a press or click of
the first button."
  (logtest buttons (logior BUTTON1_CLICKED BUTTON1_PRESSED)))

(define (set-hover! B hover)
  (unless (eq? hover (slot-ref B 'hover))
    (slot-set! B 'hover hover)
    (when hover
      (run-hook button-hover-hook B))
    (widget-render! B)))

(define (handle-mouse B m)
  "Act on the mouse event M, a list (ID X Y Z BUTTONS).  Return #t if
the button used it."
  (let ([inside (wenclose? (widget-panel B) (third m) (second m))])
    ;; Every mouse event says where the pointer is, so the button can
    ;; see the pointer leave it as well as arrive.
    (set-hover! B inside)
    (cond
     [(and inside (mouse-press? (fifth m)))
      (enqueue-symbolic-action 'focus-request B)
      (tui-button-press! B)
      #t]
     ;; The pointer merely passing over is not used up, so that other
     ;; widgets also see where it went.
     [else #f])))

(define (handle-key B c)
  (cond
   [(or (eqv? c KEY_ENTER) (eqv? c #\newline) (eqv? c #\return)
        (eqv? c #\space))
    (tui-button-press! B)
    #t]
   [else #f]))

(define-method (widget-handle-event (B <tui-button>) event)
  (cond
   [(widget-hidden? B) #f]
   [(kbd-event? event) (handle-key B (event-get-data event))]
   [(mouse-event? event) (handle-mouse B (event-get-data event))]
   [else (next-method)]))
