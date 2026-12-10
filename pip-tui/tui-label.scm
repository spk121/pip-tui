(define-module (pip-tui tui-label)
  #:use-module (oop goops)
  #:use-module (pip-tui render-lib)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui typecheck)
  #:export (<tui-label>
            tui-label?
            tui-label-new
            tui-label-display-text

            tui-label-text
            tui-label-set-text!
            tui-label-ellipsize
            tui-label-set-ellipsize!
            tui-label-line-wrap
            tui-label-set-line-wrap!

            ;; Older names, kept for existing programs.
            tui-label-hide
            tui-label-show
            tui-label-resize
            %tui-label-get-panel))

;;; tui-label

;;; A tui-label shows a block of text in a panel.  It is not
;;; interactive: the text cannot be edited or selected, and the widget
;;; cannot take the focus.

;;; Properties, in addition to those of <tui-widget>:
;;; text        a string
;;; ellipsize   #t to end lines that do not fit with an ellipsis
;;; line-wrap   #t to wrap lines that do not fit

(define-class <tui-label> (<tui-widget>)
  (text #:init-keyword #:text #:init-value "")
  (ellipsize #:init-keyword #:ellipsize #:init-value #f)
  (line-wrap #:init-keyword #:line-wrap #:init-value #t))

(define (tui-label? x)
  (is-a? x <tui-label>))

(define (check-text who text)
  (check-type who string? text "a string"))

(define-method (initialize (w <tui-label>) initargs)
  (check-text (symbol->string (class-name (class-of w)))
              (get-keyword #:text initargs ""))
  (next-method))

(define (tui-label-new y x height width . properties)
  "Create a label of HEIGHT lines and WIDTH columns with its top-left
corner at line Y, column X.  PROPERTIES are keywords and values, such as
#:text \"HP 345/368\" #:border-type 'border-light."
  (apply make <tui-label> #:y y #:x x #:height height #:width width
         properties))

(define-widget-property text tui-label-text tui-label-set-text! check-text)
(define-widget-property ellipsize tui-label-ellipsize tui-label-set-ellipsize!)
(define-widget-property line-wrap tui-label-line-wrap tui-label-set-line-wrap!)

(define-method (tui-label-display-text (w <tui-label>))
  "Return the text to draw.  Subclasses can override this to compute
the text from other properties."
  (slot-ref w 'text))

(define-method (widget-draw (w <tui-label>) coords)
  (render-text (widget-panel w) (tui-label-display-text w)
               #:coords-list coords
               #:attr (widget-attributes w)
               #:fg-color (widget-text-color w)
               #:bg-color (widget-bg-color w)
               #:valign (widget-vertical-alignment w)
               #:halign (widget-horizontal-alignment w)
               #:ellipsize (slot-ref w 'ellipsize)
               #:vert-ellipsize (slot-ref w 'ellipsize)
               #:line-wrap (slot-ref w 'line-wrap)))

(define tui-label-hide widget-hide!)
(define tui-label-show widget-show!)
(define tui-label-resize widget-resize!)
(define %tui-label-get-panel widget-panel)
