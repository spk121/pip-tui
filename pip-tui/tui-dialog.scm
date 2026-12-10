;;; (pip-tui tui-dialog) -- a message dialog with up to two buttons

;;; A tui-dialog shows a message, word-wrapped and centred, in an
;;; optionally boxed region, with zero, one or two buttons along the
;;; bottom.  A dialog without buttons has a close button, [x], at its
;;; top right instead.
;;;
;;;   Left, Right, Tab, Shift-Tab   select the other button
;;;   Enter, Space                  press the selected button
;;;   Escape                        close the dialog without a button
;;;   mouse click                   press the button, or [x], clicked
;;;
;;; The selected button is drawn in reverse.  Moving the mouse pointer
;;; over a button selects it, and over [x] highlights it.  The pointer
;;; is seen only if the program asks for mouse movement, with
;;; (mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION)), and the
;;; terminal reports it.
;;;
;;; tui-dialog-open! shows the dialog and makes it modal: until it
;;; closes, it gets every key and mouse event, and the widgets under it
;;; get none.  When a button is pressed, or the dialog is closed with
;;; [x] or Escape, it hides itself, gives the keyboard focus back, and
;;; sends the symbolic action
;;;   (dialog-close INDEX LABEL DIALOG)
;;; where INDEX is the index of the button pressed, counting from 0,
;;; and LABEL its label, or both are #f if no button was pressed.

;;; Properties, in addition to those of <tui-widget>:
;;; text            the message: a string, in which a newline starts a
;;;                 new line, or a list of strings, one per paragraph,
;;;                 which are separated by blank lines
;;; buttons         a list of zero, one or two button labels
;;; default-button  the index of the button selected when the dialog
;;;                 opens; if there is no such button, the nearest one
;;;                 is selected

(define-module (pip-tui tui-dialog)
  #:use-module (srfi srfi-1)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui action-map)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui render-lib)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui tui-button)
  #:use-module (pip-tui typecheck)
  #:export (<tui-dialog>
            tui-dialog?
            tui-dialog-new
            tui-dialog-centered
            tui-dialog-open!
            tui-dialog-close!
            tui-dialog-open?
            tui-dialog-text
            tui-dialog-set-text!
            tui-dialog-buttons
            tui-dialog-set-buttons!
            tui-dialog-default-button
            tui-dialog-set-default-button!
            tui-dialog-selected
            tui-dialog-close-hover?))

(define-class <tui-dialog> (<tui-widget>)
  (text #:init-keyword #:text #:init-value "")
  (buttons #:init-keyword #:buttons #:init-value '("OK"))
  (default-button #:init-keyword #:default-button #:init-value 0)
  (horizontal-alignment #:init-keyword #:horizontal-alignment
                        #:init-value 'center)
  (selected #:init-value 0)
  (close-hover #:init-value #f)
  ;; While the dialog is open: the action map it took over, and the
  ;; target that had the keyboard focus before.
  (action-map #:init-value #f)
  (saved-focus #:init-value #f))

(define (tui-dialog? x)
  (is-a? x <tui-dialog>))

(define (check-buttons buttons)
  (unless (and (list? buttons) (<= (length buttons) 2) (every string? buttons))
    (scm-error 'wrong-type-arg "tui-dialog"
               "expected a list of zero, one or two strings: ~s"
               (list buttons) (list buttons))))

(define (button-index D i)
  "I, or the nearest index of a button of the dialog D."
  (max 0 (min i (1- (length (slot-ref D 'buttons))))))

(define (check-text who text)
  (check-type who (lambda (t) (or (string? t) (and (list? t) (every string? t))))
              text "a string or a list of strings"))

(define (check-default-button who i)
  (check-type who exact-integer? i "an exact integer"))

(define-method (initialize (D <tui-dialog>) initargs)
  (check-buttons (get-keyword #:buttons initargs '("OK")))
  (check-text "tui-dialog-new" (get-keyword #:text initargs ""))
  (check-default-button "tui-dialog-new" (get-keyword #:default-button initargs 0))
  (next-method)
  (slot-set! D 'selected (button-index D (slot-ref D 'default-button))))

(define (tui-dialog-new y x height width text . properties)
  "Create a dialog of HEIGHT lines and WIDTH columns with its top-left
corner at line Y, column X, showing TEXT.  PROPERTIES are keywords and
values, such as #:buttons '(\"Yes\" \"No\") #:border-type
'border-light.  The dialog is shown at once but is not modal until
tui-dialog-open! is called."
  (apply make <tui-dialog> #:y y #:x x #:height height #:width width
         #:text text properties))

(define (tui-dialog-centered height width)
  "Return a layout procedure, for #:layout, that centres a dialog of
HEIGHT lines and WIDTH columns on the screen, shrinking it to fit a
smaller screen."
  (check-type "tui-dialog-centered" exact-positive-integer? height
              "a positive exact integer")
  (check-type "tui-dialog-centered" exact-positive-integer? width
              "a positive exact integer")
  (lambda (lines cols)
    (let ([h (min height lines)]
          [w (min width cols)])
      (list (quotient (- lines h) 2) (quotient (- cols w) 2) h w))))

(define-widget-property text tui-dialog-text tui-dialog-set-text!
  check-text)
(define-widget-property default-button
  tui-dialog-default-button tui-dialog-set-default-button!
  check-default-button)

(define (tui-dialog-buttons D)
  (slot-ref D 'buttons))

(define (tui-dialog-set-buttons! D buttons)
  "Set the button labels of the dialog D to BUTTONS, a list of zero, one
or two strings."
  (check-buttons buttons)
  (slot-set! D 'buttons buttons)
  (slot-set! D 'selected (button-index D (slot-ref D 'selected)))
  (widget-render! D))

(define (tui-dialog-selected D)
  "Return the index of the selected button of the dialog D, or #f if it
has no buttons."
  (and (pair? (slot-ref D 'buttons)) (slot-ref D 'selected)))

(define (tui-dialog-close-hover? D)
  "Return #t if the mouse pointer is over the [x] of the dialog D."
  (slot-ref D 'close-hover))

(define (tui-dialog-open? D)
  "Return #t if the dialog D was opened with tui-dialog-open! and has
not closed since."
  (and (slot-ref D 'action-map) #t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Geometry

(define (bordered? D)
  (not (eq? (widget-border-type D) 'border-none)))

(define (display-text D)
  (let ([text (slot-ref D 'text)])
    (if (list? text)
        (string-join text "\n\n")
        text)))

(define (close-spot D)
  "Where [x] is drawn, as a list (Y X WIDTH) relative to the panel:
on the top border, left of the corner, or in the top-right corner if
there is no border."
  (let ([w (cadr (widget-size D))])
    (list 0 (max 0 (- w (if (bordered? D) 4 3))) (min 3 w))))

(define (button-row D)
  "The line of the panel on which the buttons are drawn."
  (let ([c (widget-content-coords D)])
    (+ (coords-get-start-y c) (coords-get-height c) -1)))

(define (button-spans D)
  "Where each button is drawn, as a list of (X WIDTH) relative to the
panel.  The buttons are centred, two columns apart."
  (let* ([c (widget-content-coords D)]
         [widths (map button-text-width (slot-ref D 'buttons))]
         [gap 2]
         [total (+ (apply + widths) (* gap (max 0 (1- (length widths)))))]
         [x0 (+ (coords-get-start-x c)
                (max 0 (quotient (- (coords-get-width c) total) 2)))])
    (let loop ([widths widths] [x x0] [acc '()])
      (if (null? widths)
          (reverse acc)
          (loop (cdr widths) (+ x (car widths) gap)
                (cons (list x (car widths)) acc))))))

(define (text-coords D)
  "The region of the panel for the message: the content region, less
the button line and the blank line above it, or less the top line if
[x] is drawn there."
  (let* ([c (widget-content-coords D)]
         [h (coords-get-height c)])
    (cond
     [(coords-zero-area? c) c]
     [(pair? (slot-ref D 'buttons))
      (coords-adjust c 0 0 (- (min h 2)) 0)]
     [(and (not (bordered? D)) (zero? (coords-get-start-y c)))
      (coords-adjust c 1 0 -1 0)]
     [else c])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define-method (widget-draw (D <tui-dialog>) coords)
  (let ([pan (widget-panel D)]
        [attr (widget-attributes D)]
        [fg (widget-text-color D)]
        [bg (widget-bg-color D)]
        [tc (text-coords D)])
    (unless (coords-zero-area? tc)
      (render-text pan (display-text D)
                   #:coords-list tc
                   #:attr attr #:fg-color fg #:bg-color bg
                   #:halign (widget-horizontal-alignment D)
                   #:valign (widget-vertical-alignment D)
                   #:line-wrap #t
                   #:vert-ellipsize #t))
    (if (null? (slot-ref D 'buttons))
        (let ([spot (close-spot D)])
          (attr-set! pan attr
                     (if (slot-ref D 'close-hover)
                         (color-indices-get-color-pair-index bg fg)
                         (color-indices-get-color-pair-index fg bg)))
          (addstr pan (string-take "[x]" (third spot))
                  #:y (first spot) #:x (second spot)))
        (unless (coords-zero-area? coords)
          (let ([y (button-row D)])
            (for-each (lambda (label span i)
                        (render-button pan y (first span) (second span) label
                                       (= i (slot-ref D 'selected))
                                       #:attr attr #:fg-color fg #:bg-color bg))
                      (slot-ref D 'buttons)
                      (button-spans D)
                      (iota (length (slot-ref D 'buttons)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Opening and closing

(define (tui-dialog-open! D amap)
  "Show the dialog D above every other widget and make it modal: it
takes the keyboard focus, and every key and mouse event, in the action
map AMAP until it closes."
  (check-type "tui-dialog-open!" action-map? amap "an action map")
  (unless (tui-dialog-open? D)
    (slot-set! D 'action-map amap)
    (slot-set! D 'saved-focus (action-map-get-focus amap))
    (slot-set! D 'selected (button-index D (slot-ref D 'default-button)))
    (slot-set! D 'close-hover #f)
    (action-map-add-action-first! amap (widget-action-handler) D)
    (action-map-add-focusable! amap D)
    (action-map-set-focus! amap D)
    (widget-show! D)
    (widget-top! D)
    (widget-render! D)))

(define (tui-dialog-close! D index)
  "Close the dialog D as if the button INDEX was pressed, or without a
button if INDEX is #f: hide it, give back the keyboard focus, and send
(dialog-close INDEX LABEL D)."
  ;; Checked before the dialog is hidden, so that it is not half closed.
  (check-type "tui-dialog-close!" (lambda (i) (or (not i) (exact-integer? i)))
              index "#f or an exact integer")
  (check-range "tui-dialog-close!"
               (lambda (i) (or (not i) (< -1 i (length (slot-ref D 'buttons)))))
               index "#f or the index of a button")
  ;; In the future, pressing a button should make a click noise.
  (widget-hide! D)
  (let ([amap (slot-ref D 'action-map)]
        [saved (slot-ref D 'saved-focus)])
    (when amap
      (slot-set! D 'action-map #f)
      (slot-set! D 'saved-focus #f)
      (action-map-remove-action-entries-by-target! amap D)
      (when (and saved (action-map-focusable? amap saved))
        (action-map-set-focus! amap saved))))
  (enqueue-symbolic-action 'dialog-close
                           (list index
                                 (and index (list-ref (slot-ref D 'buttons) index))
                                 D)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events

(define (select! D i)
  (unless (eqv? i (slot-ref D 'selected))
    (slot-set! D 'selected i)
    (widget-render! D)))

(define (set-close-hover! D hover)
  (unless (eq? hover (slot-ref D 'close-hover))
    (slot-set! D 'close-hover hover)
    (widget-render! D)))

(define (press! D)
  "Press the selected button, or close the dialog if it has none."
  (tui-dialog-close! D (tui-dialog-selected D)))

(define (handle-key D c)
  (let ([n (length (slot-ref D 'buttons))])
    (cond
     [(or (eqv? c KEY_ENTER) (eqv? c #\newline) (eqv? c #\return)
          (eqv? c #\space))
      (press! D)
      #t]
     [(eqv? c #\esc)
      (tui-dialog-close! D #f)
      #t]
     [(and (positive? n)
           (or (eqv? c KEY_LEFT) (eqv? c KEY_BTAB)))
      (select! D (modulo (1- (slot-ref D 'selected)) n))
      #t]
     [(and (positive? n)
           (or (eqv? c KEY_RIGHT) (eqv? c #\tab)))
      (select! D (modulo (1+ (slot-ref D 'selected)) n))
      #t]
     ;; An open dialog is modal: other keys go nowhere.
     [else (tui-dialog-open? D)])))

(define (in-span? y x row span)
  (and (= y row)
       (<= (first span) x)
       (< x (+ (first span) (second span)))))

(define (handle-mouse D m)
  "Act on the mouse event M, a list (ID X Y Z BUTTONS).  Return #t if
the dialog used it."
  (let* ([pos (mouse-trafo (widget-panel D) (third m) (second m) #f)]
         [press (mouse-press? (fifth m))]
         [y (and pos (car pos))]
         [x (and pos (cadr pos))])
    (cond
     [(not pos)
      (set-close-hover! D #f)
      ;; An open dialog is modal: clicks outside it go nowhere.
      (tui-dialog-open? D)]
     [(null? (slot-ref D 'buttons))
      (let* ([spot (close-spot D)]
             [over (in-span? y x (first spot) (cdr spot))])
        (set-close-hover! D over)
        (when (and over press)
          (tui-dialog-close! D #f))
        (or press (tui-dialog-open? D)))]
     [else
      (let ([i (list-index (lambda (span) (in-span? y x (button-row D) span))
                           (button-spans D))])
        (when i
          (select! D i)
          (when press
            (tui-dialog-close! D i)))
        (or press (tui-dialog-open? D)))])))

(define-method (widget-handle-event (D <tui-dialog>) event)
  (cond
   [(widget-hidden? D) #f]
   [(kbd-event? event) (handle-key D (event-get-data event))]
   [(mouse-event? event) (handle-mouse D (event-get-data event))]
   [else (next-method)]))
