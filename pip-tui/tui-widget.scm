;;; (pip-tui tui-widget) -- the base class of every pip-tui widget

;;; A <tui-widget> owns an ncurses panel and the properties that every
;;; widget shares: border, padding, colours, attributes and alignment.
;;; It draws the background, border and padding, then calls the
;;; widget-draw method of the subclass to draw the contents in the
;;; space left over.

;;; Subclasses add their own slots and define
;;;   (widget-draw WIDGET COORDS)    draw the contents inside COORDS
;;;   (widget-prepare! WIDGET)       optional: compute derived state
;;;                                  before the first render
;;;   (widget-handle-event WIDGET EVENT)
;;;                                  optional: react to an event; return
;;;                                  #t to consume it

(define-module (pip-tui tui-widget)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (ncurses panel)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui action)
  #:use-module (pip-tui event)
  #:use-module (pip-tui render-lib)
  #:use-module (pip-tui pip-color-names)
  #:export (<tui-widget>
            tui-widget?
            define-widget-property

            widget-panel
            widget-content-coords
            widget-prepare!
            widget-draw
            widget-render!
            widget-handle-event
            widget-action-handler
            widget-focused?

            widget-show!
            widget-hide!
            widget-hidden?
            widget-move!
            widget-resize!
            widget-top!
            widget-bottom!
            widget-position
            widget-size

            widget-border-type
            widget-set-border-type!
            widget-horizontal-padding
            widget-set-horizontal-padding!
            widget-vertical-padding
            widget-set-vertical-padding!
            widget-attributes
            widget-set-attributes!
            widget-text-color
            widget-set-text-color!
            widget-bg-color
            widget-set-bg-color!
            widget-border-color
            widget-set-border-color!
            widget-focus-border-color
            widget-set-focus-border-color!
            widget-horizontal-alignment
            widget-set-horizontal-alignment!
            widget-vertical-alignment
            widget-set-vertical-alignment!))

;;; Properties
;;;
;;; border-type           'border-none 'border-light 'border-heavy
;;;                       'border-rounded 'border-double 'border-block
;;; horizontal-padding    cells of blank space inside the border, left
;;;                       and right
;;; vertical-padding      lines of blank space inside the border, top
;;;                       and bottom
;;; attributes            ncurses attributes, such as A_BOLD
;;; text-color            xterm colour index of the contents
;;; bg-color              xterm colour index of the background
;;; border-color          xterm colour index of the border
;;; focus-border-color    xterm colour index of the border while the
;;;                       widget has the keyboard focus, or #f to keep
;;;                       border-color
;;; horizontal-alignment  'left 'center or 'right
;;; vertical-alignment    'top 'center or 'bottom

(define-class <tui-widget> ()
  (panel #:init-value #f)
  (border-type #:init-keyword #:border-type #:init-value 'border-none)
  (horizontal-padding #:init-keyword #:horizontal-padding #:init-value 0)
  (vertical-padding #:init-keyword #:vertical-padding #:init-value 0)
  (attributes #:init-keyword #:attributes #:init-value A_NORMAL)
  (text-color #:init-keyword #:text-color #:init-value COLOR_INDEX_PIPGREEN1)
  (bg-color #:init-keyword #:bg-color #:init-value COLOR_INDEX_BLACK)
  (border-color #:init-keyword #:border-color #:init-value COLOR_INDEX_PIPGREEN1)
  (focus-border-color #:init-keyword #:focus-border-color #:init-value #f)
  (focused #:init-value #f)
  (horizontal-alignment #:init-keyword #:horizontal-alignment #:init-value 'left)
  (vertical-alignment #:init-keyword #:vertical-alignment #:init-value 'top))

(define (tui-widget? x)
  (is-a? x <tui-widget>))

;; Define GETTER and SETTER procedures for the slot SLOT of a widget.
;; The setter draws the widget again.
(define-syntax define-widget-property
  (syntax-rules ()
    ((_ slot getter setter)
     (begin
       (define (getter w)
         (slot-ref w 'slot))
       (define (setter w val)
         (slot-set! w 'slot val)
         (widget-render! w))))))

;; Creating a widget takes the keywords #:y #:x #:height and #:width
;; for the position and size of its panel, plus a keyword for each
;; property.

(define-method (initialize (w <tui-widget>) initargs)
  (next-method)
  (slot-set! w 'panel (newwin (get-keyword #:height initargs 1)
                              (get-keyword #:width initargs 1)
                              (get-keyword #:y initargs 0)
                              (get-keyword #:x initargs 0)
                              #:panel #t))
  (widget-prepare! w)
  (widget-render! w))

(define (widget-panel w)
  "Return the ncurses panel of the widget W."
  (slot-ref w 'panel))

(define (widget-content-coords w)
  "Return the coords, relative to the panel, of the region inside the
border and padding of the widget W, where widget-draw draws."
  (let* ([coords (window-relative-coords (widget-panel w))]
         [h (coords-get-height coords)]
         [wd (coords-get-width coords)]
         [coords (cond
                  [(or (eq? (slot-ref w 'border-type) 'border-none)
                       (coords-zero-area? coords))
                   coords]
                  [(or (= h 1) (= wd 1))
                   (coords-new 0 0 0 0)]
                  [else
                   (coords-adjust coords 1 1 -2 -2)])])
    (render-padding #:coords-list coords
                    #:hpad (slot-ref w 'horizontal-padding)
                    #:vpad (slot-ref w 'vertical-padding))))

(define-method (widget-prepare! (w <tui-widget>))
  #t)

(define-method (widget-draw (w <tui-widget>) coords)
  #t)

(define (widget-render! w)
  "Draw the widget W: its background, its border, then its contents
inside the border and padding."
  (let* ([pan (widget-panel w)]
         [attr (slot-ref w 'attributes)]
         [bg (slot-ref w 'bg-color)]
         [coords (render-background pan
                                    #:coords-list (window-relative-coords pan)
                                    #:attr attr
                                    #:fg-color (slot-ref w 'text-color)
                                    #:bg-color bg)]
         [coords (render-border pan
                                #:coords-list coords
                                #:attr attr
                                #:fg-color (or (and (slot-ref w 'focused)
                                                    (slot-ref w 'focus-border-color))
                                               (slot-ref w 'border-color))
                                #:bg-color bg
                                #:border-type (slot-ref w 'border-type))]
         [coords (render-padding #:coords-list coords
                                 #:hpad (slot-ref w 'horizontal-padding)
                                 #:vpad (slot-ref w 'vertical-padding))])
    (widget-draw w coords)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events

;; A widget registered with action-map-add-focusable! is told when it
;; gains or loses the keyboard focus by the symbolic events
;; (focus-in . WIDGET) and (focus-out . WIDGET).  Subclasses that
;; override widget-handle-event should call (next-method) for events
;; they do not handle, so that these reach this method.

(define-method (widget-handle-event (w <tui-widget>) event)
  (when (symbolic-event? event)
    (let ([data (event-get-data event)])
      (when (eq? (cdr data) w)
        (case (car data)
          [(focus-in)
           (slot-set! w 'focused #t)
           (widget-render! w)]
          [(focus-out)
           (slot-set! w 'focused #f)
           (widget-render! w)]))))
  #f)

(define (widget-focused? w)
  "Return #t if the widget W has the keyboard focus."
  (slot-ref w 'focused))

(define (widget-action-handler)
  "Return an <action> that passes each event to widget-handle-event of
its target widget."
  (action-new "tui-widget" #t '()
              (lambda (w event state)
                (widget-handle-event w event))
              #f))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Properties

(define-widget-property border-type
  widget-border-type widget-set-border-type!)
(define-widget-property horizontal-padding
  widget-horizontal-padding widget-set-horizontal-padding!)
(define-widget-property vertical-padding
  widget-vertical-padding widget-set-vertical-padding!)
(define-widget-property attributes
  widget-attributes widget-set-attributes!)
(define-widget-property text-color
  widget-text-color widget-set-text-color!)
(define-widget-property bg-color
  widget-bg-color widget-set-bg-color!)
(define-widget-property border-color
  widget-border-color widget-set-border-color!)
(define-widget-property focus-border-color
  widget-focus-border-color widget-set-focus-border-color!)
(define-widget-property horizontal-alignment
  widget-horizontal-alignment widget-set-horizontal-alignment!)
(define-widget-property vertical-alignment
  widget-vertical-alignment widget-set-vertical-alignment!)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Panel operations

(define (widget-show! w)
  (show-panel (widget-panel w)))

(define (widget-hide! w)
  (hide-panel (widget-panel w)))

(define (widget-hidden? w)
  (panel-hidden? (widget-panel w)))

(define (widget-move! w y x)
  "Move the top-left corner of the widget W to line Y, column X."
  (move-panel (widget-panel w) y x))

(define (widget-resize! w height width)
  "Resize the widget W and draw it again."
  (resize (widget-panel w) height width)
  (widget-render! w))

(define (widget-top! w)
  "Put the widget W above every other widget."
  (top-panel (widget-panel w)))

(define (widget-bottom! w)
  "Put the widget W below every other widget."
  (bottom-panel (widget-panel w)))

(define (widget-position w)
  "Return the line and column of the top-left corner of the widget W,
as a list (Y X)."
  (getbegyx (widget-panel w)))

(define (widget-size w)
  "Return the height and width of the widget W, as a list (HEIGHT
WIDTH)."
  (getmaxyx (widget-panel w)))
