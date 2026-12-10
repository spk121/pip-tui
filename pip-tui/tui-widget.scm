;;; (pip-tui tui-widget) -- the base class of every pip-tui widget

;;; A <tui-widget> owns an ncurses panel and the properties that every
;;; widget shares: border, padding, colours, attributes and alignment.
;;; It draws the background, border and padding, then calls the
;;; widget-draw method of the subclass to draw the contents in the
;;; space left over.

;;; Subclasses add their own slots and define
;;;   (widget-draw WIDGET COORDS)    draw the contents inside COORDS
;;;   (widget-prepare! WIDGET)       optional: compute derived state;
;;;                                  called before the first render and
;;;                                  whenever a property or the size
;;;                                  changes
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
  #:use-module (pip-tui border)
  #:use-module (pip-tui typecheck)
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
            widget-place!
            widget-layout
            widget-set-layout!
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
;;; layout                #f, or a procedure that takes the number of
;;;                       lines and columns of the screen and returns
;;;                       the widget's position and size as a list
;;;                       (Y X HEIGHT WIDTH).  It sets the initial
;;;                       position and size, replacing #:y #:x #:height
;;;                       and #:width, and is called again whenever the
;;;                       terminal is resized.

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
  (vertical-alignment #:init-keyword #:vertical-alignment #:init-value 'top)
  (layout #:init-keyword #:layout #:init-value #f))

(define (tui-widget? x)
  (is-a? x <tui-widget>))

;; The checks of the properties of every widget, by slot.  Each raises
;; an error naming WHO if VAL cannot be the value of SLOT.
(define (color-index? x)
  (and (exact-integer? x) (<= 0 x 255)))

(define (check-widget-property who slot val)
  (case slot
    ((border-type)
     ;; border-char knows the border types, and raises the error.
     (border-left-char val))
    ((horizontal-padding vertical-padding)
     (check-type who exact-non-negative-integer? val
                 "an exact non-negative integer"))
    ((attributes)
     (check-type who exact-integer? val "an exact integer"))
    ((text-color bg-color border-color)
     (check-type who color-index? val "a colour index from 0 to 255"))
    ((focus-border-color)
     (check-type who (lambda (c) (or (not c) (color-index? c))) val
                 "#f or a colour index from 0 to 255"))
    ((horizontal-alignment)
     (check-type who (lambda (a) (memq a '(left center right))) val
                 "one of left, center or right"))
    ((vertical-alignment)
     (check-type who (lambda (a) (memq a '(top center bottom))) val
                 "one of top, center or bottom"))
    ((layout)
     (check-type who (lambda (l) (or (not l) (procedure? l))) val
                 "a procedure or #f"))
    (else #t)))

(define widget-properties
  '(border-type horizontal-padding vertical-padding attributes text-color
    bg-color border-color focus-border-color horizontal-alignment
    vertical-alignment layout))

;; Define GETTER and SETTER procedures for the slot SLOT of a widget.
;; The setter checks the value, recomputes derived state, since
;; properties such as the border and padding change the space for the
;; contents, then draws the widget again.
;; With CHECK, a procedure of the setter's name and the value, the setter
;; checks the value with it instead.
(define-syntax define-widget-property
  (syntax-rules ()
    ((_ slot getter setter)
     (define-widget-property slot getter setter
       (lambda (who val) (check-widget-property who 'slot val))))
    ((_ slot getter setter check)
     (begin
       (define (getter w)
         (slot-ref w 'slot))
       (define (setter w val)
         (check (symbol->string 'setter) val)
         (slot-set! w 'slot val)
         (widget-prepare! w)
         (widget-render! w))))))

(define (check-place who place)
  ;; PLACE is (Y X HEIGHT WIDTH).  ncurses makes a window of height or
  ;; width 0 as big as the screen, so they must be positive.
  (check-type who (lambda (p) (and (list? p) (= 4 (length p))
                                   (and-map exact-integer? p)))
              place "a list of four exact integers, (Y X HEIGHT WIDTH)")
  (check-range who (lambda (n) (>= n 0)) (car place) "a line, 0 or more")
  (check-range who (lambda (n) (>= n 0)) (cadr place) "a column, 0 or more")
  (check-range who positive? (caddr place) "a positive height")
  (check-range who positive? (cadddr place) "a positive width"))

;; Creating a widget takes the keywords #:y #:x #:height and #:width
;; for the position and size of its panel, plus a keyword for each
;; property.

(define (screen-layout w)
  "Return the (Y X HEIGHT WIDTH) that the layout procedure of the widget
W gives for the current screen size."
  (let* ([size (getmaxyx (stdscr))]
         [place ((slot-ref w 'layout) (car size) (cadr size))])
    (check-type "screen-layout"
                (lambda (p) (and (list? p) (= 4 (length p))
                                 (and-map exact-integer? p)))
                place "a list of four exact integers, (Y X HEIGHT WIDTH)")
    ;; On a screen too small for it, a widget is at least 1 x 1.
    (list (max 0 (car place)) (max 0 (cadr place))
          (max 1 (caddr place)) (max 1 (cadddr place)))))

(define-method (initialize (w <tui-widget>) initargs)
  (next-method)
  (let ([who (symbol->string (class-name (class-of w)))])
    (for-each (lambda (slot)
                (check-widget-property who slot (slot-ref w slot)))
              widget-properties))
  (let ([place (if (slot-ref w 'layout)
                   (screen-layout w)
                   (list (get-keyword #:y initargs 0)
                         (get-keyword #:x initargs 0)
                         (get-keyword #:height initargs 1)
                         (get-keyword #:width initargs 1)))])
    (check-place (symbol->string (class-name (class-of w))) place)
    (slot-set! w 'panel (newwin (list-ref place 2) (list-ref place 3)
                                (list-ref place 0) (list-ref place 1)
                                #:panel #t)))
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

;; On a resize event, a widget with a layout procedure moves and
;; resizes itself to fit the new screen.

;; A widget registered with action-map-add-focusable! is told when it
;; gains or loses the keyboard focus by the symbolic events
;; (focus-in . WIDGET) and (focus-out . WIDGET).  Subclasses that
;; override widget-handle-event should call (next-method) for events
;; they do not handle, so that these reach this method.

(define-method (widget-handle-event (w <tui-widget>) event)
  (when (and (resize-event? event) (slot-ref w 'layout))
    (apply widget-place! w (screen-layout w)))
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
its target widget.  A hidden widget gets no key or mouse events, so
that the widgets of a page that is not shown cannot be used."
  (action-new "tui-widget" #t '()
              (lambda (w event state)
                (if (and (or (kbd-event? event) (mouse-event? event))
                         (widget-hidden? w))
                    #f
                    (widget-handle-event w event)))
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

(define (widget-layout w)
  (slot-ref w 'layout))

(define (widget-set-layout! w layout)
  "Set the layout procedure of the widget W, and apply it now."
  (check-widget-property "widget-set-layout!" 'layout layout)
  (slot-set! w 'layout layout)
  (when layout
    (apply widget-place! w (screen-layout w))))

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
  (check-type "widget-move!" exact-integer? y "an exact integer")
  (check-type "widget-move!" exact-integer? x "an exact integer")
  (move-panel (widget-panel w) y x))

(define (widget-resize! w height width)
  "Resize the widget W and draw it again.  A widget is at least 1 x 1:
a height or width of 0 is 1."
  (check-type "widget-resize!" exact-non-negative-integer? height
              "an exact non-negative integer")
  (check-type "widget-resize!" exact-non-negative-integer? width
              "an exact non-negative integer")
  (resize (widget-panel w) (max 1 height) (max 1 width))
  ;; The panel library repaints what a panel uncovers when it moves,
  ;; but not when its window shrinks, so mark everything underneath
  ;; as changed.
  (touchwin (stdscr))
  (panels-for-each touchwin)
  ;; Derived state, such as wrapped text, may depend on the size.
  (widget-prepare! w)
  (widget-render! w))

(define (widget-place! w y x height width)
  "Resize the widget W and move its top-left corner to line Y, column
X.  It is resized first: a window can only be moved to where it fits on
the screen."
  (widget-resize! w height width)
  (widget-move! w y x))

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
