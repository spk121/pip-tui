(define-module (pip-tui tui-progress-bar)
  #:use-module (oop goops)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui pip-color-names)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui render-lib)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui typecheck)
  #:export (<tui-progress-bar>
            tui-progress-bar?
            tui-progress-bar-new

            tui-progress-bar-fraction
            tui-progress-bar-set-fraction!
            tui-progress-bar-text
            tui-progress-bar-set-text!
            tui-progress-bar-text-location
            tui-progress-bar-set-text-location!
            tui-progress-bar-bar-fg-color
            tui-progress-bar-set-bar-fg-color!
            tui-progress-bar-bar-bg-color
            tui-progress-bar-set-bar-bg-color!

            ;; Older names, kept for existing programs.
            tui-progress-bar-resize
            tui-progress-bar-getbegyx
            tui-progress-bar-getmaxyx))

;;; tui-progress-bar

;;; A tui-progress-bar shows a short text and a bar filled to a
;;; fraction of its width.

;;; Properties, in addition to those of <tui-widget>:
;;; text           a short string
;;; text-location  'left to put the text before the bar on the same
;;;                line, or 'top to put it on the line above
;;; fraction       how full the bar is, from 0.0 to 1.0
;;; bar-fg-color   xterm colour index of the filled part of the bar
;;; bar-bg-color   xterm colour index of the empty part of the bar

(define-class <tui-progress-bar> (<tui-widget>)
  (text-color #:init-keyword #:text-color #:init-value COLOR_INDEX_WHITE)
  (border-color #:init-keyword #:border-color #:init-value COLOR_INDEX_BLACK)
  (text #:init-keyword #:text #:init-value "")
  (text-location #:init-keyword #:text-location #:init-value 'left)
  (fraction #:init-keyword #:fraction #:init-value 0.0)
  (bar-fg-color #:init-keyword #:bar-fg-color #:init-value COLOR_INDEX_WHITE)
  (bar-bg-color #:init-keyword #:bar-bg-color #:init-value COLOR_INDEX_GREY37))

(define (tui-progress-bar? x)
  (is-a? x <tui-progress-bar>))

(define (rename-keyword plist old new)
  "Return the keyword/value list PLIST with the keyword OLD replaced by
NEW."
  (map (lambda (x) (if (eq? x old) new x)) plist))

(define (check-fraction who f)
  (check-type who (lambda (f) (and (real? f) (not (nan? f)))) f "a real number"))

(define (check-text who text)
  (check-type who string? text "a string"))

(define (check-text-location who loc)
  (check-type who (lambda (l) (memq l '(left top))) loc "left or top"))

(define (check-color who c)
  (check-type who (lambda (c) (and (exact-integer? c) (<= 0 c 255))) c
              "a colour index from 0 to 255"))

(define-method (initialize (w <tui-progress-bar>) initargs)
  (check-fraction "tui-progress-bar-new" (get-keyword #:fraction initargs 0.0))
  (check-text "tui-progress-bar-new" (get-keyword #:text initargs ""))
  (check-text-location "tui-progress-bar-new" (get-keyword #:text-location initargs 'left))
  (check-color "tui-progress-bar-new" (get-keyword #:bar-fg-color initargs COLOR_INDEX_WHITE))
  (check-color "tui-progress-bar-new" (get-keyword #:bar-bg-color initargs COLOR_INDEX_GREY37))
  (next-method))

(define (tui-progress-bar-new y x height width . properties)
  "Create a progress bar of HEIGHT lines and WIDTH columns with its
top-left corner at line Y, column X.  PROPERTIES are keywords and
values, such as #:text \"LEVEL 48\" #:fraction 0.2.  #:text-attributes
is accepted as another name for #:attributes."
  (apply make <tui-progress-bar> #:y y #:x x #:height height #:width width
         (rename-keyword properties #:text-attributes #:attributes)))

(define-widget-property fraction
  tui-progress-bar-fraction tui-progress-bar-set-fraction!
  check-fraction)
(define-widget-property text
  tui-progress-bar-text tui-progress-bar-set-text!
  check-text)
(define-widget-property text-location
  tui-progress-bar-text-location tui-progress-bar-set-text-location!
  check-text-location)
(define-widget-property bar-fg-color
  tui-progress-bar-bar-fg-color tui-progress-bar-set-bar-fg-color!
  check-color)
(define-widget-property bar-bg-color
  tui-progress-bar-bar-bg-color tui-progress-bar-set-bar-bg-color!
  check-color)

(define (draw-text w coords)
  "Draw the text of the progress bar W inside COORDS, and return the
coords left over for the bar."
  (let ([text (slot-ref w 'text)]
        [width (coords-get-width coords)])
    (render-text (widget-panel w) text
                 #:coords-list coords
                 #:attr (widget-attributes w)
                 #:fg-color (widget-text-color w)
                 #:bg-color (widget-bg-color w))
    (cond
     [(string-null? text)
      ;; With no text, the bar has all the room.
      coords]
     [(eqv? (slot-ref w 'text-location) 'top)
      ;; The text is above the bar, which loses a line.
      (coords-adjust coords 1 0 -1 0)]
     [else
      ;; The text is to the left of the bar, which loses the width of
      ;; the text plus a one-cell gutter.
      (let ([text-width (string-width
                         (string-trim-right-to-width text (max 0 (1- width))))])
        (coords-adjust coords 0 (1+ text-width) 0 (- (1+ text-width))))])))

(define-method (widget-draw (w <tui-progress-bar>) coords)
  (render-bar (widget-panel w) (slot-ref w 'fraction)
              #:coords-list (draw-text w coords)
              #:fg-color (slot-ref w 'bar-fg-color)
              #:bg-color (slot-ref w 'bar-bg-color)))

(define tui-progress-bar-resize widget-resize!)
(define tui-progress-bar-getbegyx widget-position)
(define tui-progress-bar-getmaxyx widget-size)
