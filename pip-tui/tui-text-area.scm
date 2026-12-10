;;; (pip-tui tui-text-area) -- multi-line text editing with buttons

;;; A tui-text-area edits several lines of text, with up to two
;;; buttons, by default OK and Cancel, along the bottom.  Lines are not
;;; wrapped: the text scrolls up and down, and sideways, to keep the
;;; cursor in view.
;;;
;;; In the text:
;;;   printable keys        insert at the cursor
;;;   Enter                 start a new line
;;;   Backspace, Delete     delete before or at the cursor, joining
;;;                         lines at either end of a line
;;;   arrow keys            move the cursor
;;;   Home, Ctrl-A          move to the start of the line
;;;   End, Ctrl-E           move to the end of the line
;;;   Page Up, Page Down    move by a screenful
;;;   Tab                   go to the first button
;;;
;;; On a button:
;;;   Enter, Space          press it
;;;   Left, Right           go to the other button
;;;   Tab, Shift-Tab        go to the next or previous button, or back
;;;                         to the text
;;;
;;; Tab on the last button, and Shift-Tab in the text, are not used,
;;; so the action map moves the focus to the next or previous widget.
;;;
;;; With the mouse, a click in the text moves the cursor there, the
;;; wheel moves it up and down, and a click on a button presses it.  A
;;; button is highlighted while the mouse pointer is over it, or while
;;; it has the keyboard focus.
;;;
;;; Pressing the first button sends (text-area-submit TEXT AREA) and
;;; the second (text-area-cancel TEXT AREA), where TEXT is the whole
;;; text, with its lines separated by newlines.  Any edit sends
;;; (text-area-change TEXT AREA).

;;; Properties, in addition to those of <tui-widget>:
;;; text      the text, a string; newlines separate its lines
;;; buttons   a list of zero, one or two button labels

(define-module (pip-tui tui-text-area)
  #:use-module (srfi srfi-1)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui tui-button)
  #:use-module (pip-tui tui-entry)
  #:use-module (pip-tui typecheck)
  #:export (<tui-text-area>
            tui-text-area?
            tui-text-area-new
            tui-text-area-text
            tui-text-area-set-text!
            tui-text-area-lines
            tui-text-area-cursor
            tui-text-area-set-cursor!
            tui-text-area-buttons
            tui-text-area-set-buttons!
            tui-text-area-part
            tui-text-area-hover))

(define-class <tui-text-area> (<tui-widget>)
  ;; The text, as a list of lines without newlines.
  (lines #:init-value '(""))
  (buttons #:init-keyword #:buttons #:init-value '("OK" "Cancel"))
  ;; The cursor, as a line and the index of a character in it.
  (row #:init-value 0)
  (col #:init-value 0)
  ;; The first line shown, and the first column of the text shown.
  (top #:init-value 0)
  (left #:init-value 0)
  ;; Where the keyboard is: #f for the text, or a button's index.
  (part #:init-value #f)
  ;; The index of the button the mouse pointer is over, or #f.
  (hover #:init-value #f))

(define (tui-text-area? x)
  (is-a? x <tui-text-area>))

(define (check-buttons buttons)
  (unless (and (list? buttons) (<= (length buttons) 2) (every string? buttons))
    (scm-error 'wrong-type-arg "tui-text-area"
               "expected a list of zero, one or two strings: ~s"
               (list buttons) (list buttons))))

(define-method (initialize (A <tui-text-area>) initargs)
  (check-buttons (get-keyword #:buttons initargs '("OK" "Cancel")))
  (next-method)
  (tui-text-area-set-text! A (get-keyword #:text initargs "")))

(define (tui-text-area-new y x height width . properties)
  "Create a text area of HEIGHT lines and WIDTH columns with its
top-left corner at line Y, column X.  PROPERTIES are keywords and
values, such as #:text \"Dear diary,\" #:buttons '(\"Save\" \"Cancel\")
#:border-type 'border-light."
  (apply make <tui-text-area> #:y y #:x x #:height height #:width width
         properties))

(define (lines A) (slot-ref A 'lines))

(define (tui-text-area-lines A)
  "The lines of the text of the text area A, as a list of strings."
  (lines A))

(define (tui-text-area-text A)
  "The text of the text area A, its lines separated by newlines."
  (string-join (lines A) "\n"))

(define (tui-text-area-set-text! A text)
  "Set the text of the text area A to TEXT, with the cursor at its
start.  This does not send text-area-change."
  (check-type "tui-text-area-set-text!" string? text "a string")
  (slot-set! A 'lines (string-split text #\newline))
  (slot-set! A 'row 0)
  (slot-set! A 'col 0)
  (slot-set! A 'top 0)
  (slot-set! A 'left 0)
  (widget-render! A))

(define (tui-text-area-cursor A)
  "The cursor of the text area A, as a list of its line and the index
of the character it is on."
  (list (slot-ref A 'row) (slot-ref A 'col)))

(define (tui-text-area-set-cursor! A row col)
  "Move the cursor of the text area A to line ROW, character COL, or
the nearest place in the text."
  (check-type "tui-text-area-set-cursor!" exact-integer? row "an exact integer")
  (check-type "tui-text-area-set-cursor!" exact-integer? col "an exact integer")
  (let* ([row (max 0 (min row (1- (length (lines A)))))]
         [col (max 0 (min col (string-length (list-ref (lines A) row))))])
    (slot-set! A 'row row)
    (slot-set! A 'col col)
    (widget-render! A)))

(define (tui-text-area-buttons A)
  (slot-ref A 'buttons))

(define (tui-text-area-set-buttons! A buttons)
  (check-buttons buttons)
  (slot-set! A 'buttons buttons)
  (slot-set! A 'part #f)
  (slot-set! A 'hover #f)
  (widget-render! A))

(define (tui-text-area-part A)
  "Where the keyboard is in the text area A: #f for the text, or the
index of a button."
  (slot-ref A 'part))

(define (tui-text-area-hover A)
  "The index of the button the mouse pointer is over, or #f."
  (slot-ref A 'hover))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Geometry

(define (text-coords A)
  "The region of the panel for the text: the content region, less the
button line and the blank line above it."
  (let* ([c (widget-content-coords A)]
         [h (coords-get-height c)])
    (if (and (pair? (slot-ref A 'buttons)) (not (coords-zero-area? c)))
        (coords-adjust c 0 0 (- (min h 2)) 0)
        c)))

(define (button-row A)
  (let ([c (widget-content-coords A)])
    (+ (coords-get-start-y c) (coords-get-height c) -1)))

(define (button-spans A)
  "Where each button is drawn, as a list of (X WIDTH) relative to the
panel: centred, two columns apart."
  (let* ([c (widget-content-coords A)]
         [widths (map button-text-width (slot-ref A 'buttons))]
         [gap 2]
         [total (+ (apply + widths) (* gap (max 0 (1- (length widths)))))]
         [end (+ (coords-get-start-x c) (coords-get-width c))]
         [x0 (+ (coords-get-start-x c)
                (max 0 (quotient (- (coords-get-width c) total) 2)))])
    (let loop ([widths widths] [x x0] [acc '()])
      (if (null? widths)
          (reverse acc)
          (let* ([x (min x end)]
                 [width (min (car widths) (- end x))])
            (loop (cdr widths) (+ x width gap)
                  (cons (list x width) acc)))))))

(define (column-of line i)
  "The column at which character I of LINE starts."
  (string-width (substring line 0 (min i (string-length line)))))

(define (scroll-to-cursor! A h w)
  "Scroll so that the cursor is in the H lines and W columns of the
text, with room for the cursor cell itself."
  (let* ([row (slot-ref A 'row)]
         [line (list-ref (lines A) row)]
         [col (slot-ref A 'col)]
         [x (column-of line col)]
         [cw (if (< col (string-length line))
                 (string-width (string (string-ref line col)))
                 1)])
    (cond
     [(< row (slot-ref A 'top)) (slot-set! A 'top row)]
     [(>= row (+ (slot-ref A 'top) h)) (slot-set! A 'top (- row h -1))])
    (cond
     [(< x (slot-ref A 'left)) (slot-set! A 'left x)]
     [(> (+ x cw) (+ (slot-ref A 'left) w)) (slot-set! A 'left (- (+ x cw) w))])))

(define (visible-part line left w)
  "The characters of LINE in the W columns from column LEFT, and the
column, relative to LEFT, where they start."
  (let* ([start (index-at-column line 0 left)]
         [offset (- (column-of line start) left)]
         ;; A wide character cut by the left edge is not shown.
         [start (if (negative? offset)
                    (min (1+ start) (string-length line))
                    start)]
         [offset (max 0 (- (column-of line start) left))])
    (let loop ([i start] [x offset])
      (if (>= i (string-length line))
          (values (substring line start i) offset)
          (let ([cw (string-width (string (string-ref line i)))])
            (if (> (+ x cw) w)
                (values (substring line start i) offset)
                (loop (1+ i) (+ x cw))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define-method (widget-draw (A <tui-text-area>) coords)
  (unless (coords-zero-area? coords)
    (let* ([pan (widget-panel A)]
           [attr (widget-attributes A)]
           [fg (widget-text-color A)]
           [bg (widget-bg-color A)]
           [tc (text-coords A)]
           [y0 (coords-get-start-y tc)]
           [x0 (coords-get-start-x tc)]
           [h (coords-get-height tc)]
           [w (coords-get-width tc)])
      (unless (coords-zero-area? tc)
        (scroll-to-cursor! A h w)
        (attr-set! pan attr (color-indices-get-color-pair-index fg bg))
        (let ([top (slot-ref A 'top)]
              [left (slot-ref A 'left)])
          (for-each
           (lambda (r)
             (when (< (+ top r) (length (lines A)))
               (call-with-values
                   (lambda () (visible-part (list-ref (lines A) (+ top r)) left w))
                 (lambda (str offset)
                   (addstr pan str #:y (+ y0 r) #:x (+ x0 offset))))))
           (iota h))
          (when (and (widget-focused? A) (not (slot-ref A 'part)))
            (let* ([line (list-ref (lines A) (slot-ref A 'row))]
                   [col (slot-ref A 'col)])
              (attr-set! pan attr (color-indices-get-color-pair-index bg fg))
              (addstr pan (if (< col (string-length line))
                              (string (string-ref line col))
                              " ")
                      #:y (+ y0 (- (slot-ref A 'row) top))
                      #:x (+ x0 (- (column-of line col) left)))))))
      (when (pair? (slot-ref A 'buttons))
        (for-each (lambda (label span i)
                    (render-button pan (button-row A) (first span) (second span) label
                                   (or (eqv? i (slot-ref A 'hover))
                                       (and (widget-focused? A)
                                            (eqv? i (slot-ref A 'part))))
                                   #:attr attr #:fg-color fg #:bg-color bg))
                  (slot-ref A 'buttons)
                  (button-spans A)
                  (iota (length (slot-ref A 'buttons))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Editing

(define (set-lines! A ls row col)
  (slot-set! A 'lines ls)
  (slot-set! A 'row row)
  (slot-set! A 'col col)
  (widget-render! A)
  (enqueue-symbolic-action 'text-area-change (list (tui-text-area-text A) A)))

(define (replace-line ls row new)
  "LS with line ROW replaced by the lines NEW."
  (append (take ls row) new (drop ls (1+ row))))

(define (press-button! A i)
  ;; In the future, pressing a button should make a click noise.
  (enqueue-symbolic-action (if (= i 0) 'text-area-submit 'text-area-cancel)
                           (list (tui-text-area-text A) A)))

(define (set-part! A part)
  (slot-set! A 'part part)
  (widget-render! A))

(define (text-height A)
  (max 1 (coords-get-height (text-coords A))))

(define (handle-text-key A c)
  (let* ([ls (lines A)]
         [row (slot-ref A 'row)]
         [col (slot-ref A 'col)]
         [line (list-ref ls row)]
         [len (string-length line)]
         [n (length ls)])
    (define (move! r c)
      (tui-text-area-set-cursor! A r c)
      #t)
    ;; Moving up or down keeps the cursor near the same column.
    (define (move-rows! dr)
      (let ([r (max 0 (min (1- n) (+ row dr)))])
        (move! r (index-at-column (list-ref ls r) 0 (column-of line col)))))
    (cond
     [(or (eqv? c KEY_ENTER) (eqv? c #\newline) (eqv? c #\return))
      (set-lines! A (replace-line ls row (list (substring line 0 col) (substring line col)))
                  (1+ row) 0)
      #t]
     [(insertable-char? c)
      (set-lines! A (replace-line ls row (list (string-append (substring line 0 col)
                                                              (string c)
                                                              (substring line col))))
                  row (1+ col))
      #t]
     [(backspace-key? c)
      (cond
       [(positive? col)
        (set-lines! A (replace-line ls row (list (string-append (substring line 0 (1- col))
                                                                (substring line col))))
                    row (1- col))]
       [(positive? row)
        (let ([prev (list-ref ls (1- row))])
          (set-lines! A (replace-line (replace-line ls row '()) (1- row)
                                      (list (string-append prev line)))
                      (1- row) (string-length prev)))])
      #t]
     [(eqv? c KEY_DC)
      (cond
       [(< col len)
        (set-lines! A (replace-line ls row (list (string-append (substring line 0 col)
                                                                (substring line (1+ col)))))
                    row col)]
       [(< row (1- n))
        (set-lines! A (replace-line (replace-line ls (1+ row) '()) row
                                    (list (string-append line (list-ref ls (1+ row)))))
                    row col)])
      #t]
     [(eqv? c KEY_LEFT)
      (cond
       [(positive? col) (move! row (1- col))]
       [(positive? row) (move! (1- row) (string-length (list-ref ls (1- row))))]
       [else #t])]
     [(eqv? c KEY_RIGHT)
      (cond
       [(< col len) (move! row (1+ col))]
       [(< row (1- n)) (move! (1+ row) 0)]
       [else #t])]
     [(eqv? c KEY_UP) (move-rows! -1)]
     [(eqv? c KEY_DOWN) (move-rows! 1)]
     [(eqv? c KEY_PPAGE) (move-rows! (- (text-height A)))]
     [(eqv? c KEY_NPAGE) (move-rows! (text-height A))]
     [(or (eqv? c KEY_HOME) (eqv? c #\soh)) (move! row 0)]
     [(or (eqv? c KEY_END) (eqv? c #\enq)) (move! row len)]
     [(and (eqv? c #\tab) (pair? (slot-ref A 'buttons)))
      (set-part! A 0)
      #t]
     [else #f])))

(define (handle-button-key A c)
  (let ([i (slot-ref A 'part)]
        [n (length (slot-ref A 'buttons))])
    (cond
     [(or (eqv? c KEY_ENTER) (eqv? c #\newline) (eqv? c #\return) (eqv? c #\space))
      (press-button! A i)
      #t]
     [(or (eqv? c KEY_LEFT) (eqv? c KEY_RIGHT))
      (set-part! A (modulo (+ i (if (eqv? c KEY_LEFT) -1 1)) n))
      #t]
     [(eqv? c #\tab)
      (if (< (1+ i) n)
          (begin (set-part! A (1+ i)) #t)
          ;; Past the last button: leave the text area.
          #f)]
     [(eqv? c KEY_BTAB)
      (set-part! A (if (zero? i) #f (1- i)))
      #t]
     [else #f])))

(define (handle-key A c)
  (if (slot-ref A 'part)
      (handle-button-key A c)
      (handle-text-key A c)))

(define (set-hover! A i)
  (unless (eqv? i (slot-ref A 'hover))
    (slot-set! A 'hover i)
    (widget-render! A)))

(define (handle-mouse A m)
  (let* ([pos (mouse-trafo (widget-panel A) (third m) (second m) #f)]
         [buttons (fifth m)]
         [press (logtest buttons (logior BUTTON1_CLICKED BUTTON1_PRESSED))]
         [y (and pos (car pos))]
         [x (and pos (cadr pos))]
         [b (and pos
                 (pair? (slot-ref A 'buttons))
                 (= y (button-row A))
                 (list-index (lambda (span)
                               (and (<= (first span) x)
                                    (< x (+ (first span) (second span)))))
                             (button-spans A)))])
    (set-hover! A b)
    (cond
     [(not pos) #f]
     [(logtest buttons (logior BUTTON4_PRESSED BUTTON5_PRESSED))
      (enqueue-symbolic-action 'focus-request A)
      (handle-text-key A (if (logtest buttons BUTTON4_PRESSED) KEY_UP KEY_DOWN))
      #t]
     [(and press b)
      (enqueue-symbolic-action 'focus-request A)
      (slot-set! A 'part b)
      (widget-render! A)
      (press-button! A b)
      #t]
     [press
      (enqueue-symbolic-action 'focus-request A)
      (let* ([tc (text-coords A)]
             [r (- y (coords-get-start-y tc))]
             [cx (- x (coords-get-start-x tc))])
        (slot-set! A 'part #f)
        (if (and (< -1 r (coords-get-height tc)) (< -1 cx (coords-get-width tc)))
            (let ([row (+ r (slot-ref A 'top))])
              (if (< row (length (lines A)))
                  (tui-text-area-set-cursor!
                   A row (index-at-column (list-ref (lines A) row) 0
                                          (+ cx (slot-ref A 'left))))
                  (tui-text-area-set-cursor!
                   A row (string-length (last (lines A))))))
            (widget-render! A)))
      #t]
     ;; The pointer merely passing over is not used up.
     [else #f])))

(define-method (widget-handle-event (A <tui-text-area>) event)
  (cond
   [(kbd-event? event) (handle-key A (event-get-data event))]
   [(mouse-event? event) (handle-mouse A (event-get-data event))]
   [else
    ;; Coming back with the keyboard starts in the text.
    (when (and (symbolic-event? event)
               (equal? (event-get-data event) (cons 'focus-in A)))
      (slot-set! A 'part #f))
    (next-method)]))
