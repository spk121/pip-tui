;;; (pip-tui tui-image) -- widgets that draw renderings of images

;;; Two widgets draw the renderings of (pip-tui image): sextant
;;; characters in pairs of xterm colours.
;;;
;;; A tui-image draws one rendering, at a place on the screen, in a
;;; frame if it has a border.  tui-image-new makes it just big enough:
;;;
;;;   (define r (image-renderings (load-png "map.png")))
;;;   (tui-image-new 2 4 (assq-ref r 'small) #:border-type 'border-light)
;;;
;;; A tui-image-viewer draws an image in a frame, at any of the sizes
;;; of its renderings, with buttons to choose the size on the bottom
;;; edge of the frame: [S] [M] [L].  When the image is bigger than the
;;; frame, only part of it shows, and the user moves it about:
;;;
;;;   mouse drag        move the image with the pointer
;;;   mouse wheel       the next size up or down, keeping the point
;;;                     under the pointer in place
;;;   click on [S] ...  that size
;;;
;;; and, while the viewer has the keyboard focus:
;;;
;;;   arrows            move the view a cell
;;;   + and -           the next size up or down
;;;
;;; A click on the image that does not move it names the pixel of the
;;; original image under the pointer, so that the image can be a map:
;;; the viewer sends the symbolic action
;;;   (image-click X Y VIEWER)
;;; with X and Y in pixels of the image the renderings were made from.
;;; When the size changes, it sends
;;;   (image-zoom SIZE VIEWER)
;;;
;;; A drag is seen only if the program asks for mouse movement, with
;;; (mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION)), and the
;;; terminal reports it.  Register the viewer with
;;; action-map-add-focusable! for it to take the focus when clicked.
;;;
;;; An image smaller than its space is centred in it, on the widget's
;;; background colour.

;;; Properties of tui-image, in addition to those of <tui-widget>:
;;; rendering   the rendering drawn
;;;
;;; The rendering is placed by horizontal-alignment and
;;; vertical-alignment when it is smaller than the space inside the
;;; frame, and cut off on the right and at the bottom when it is
;;; bigger.

;;; Properties of tui-image-viewer, in addition to those of
;;; <tui-widget>:
;;; renderings  an alist of size names and renderings, as
;;;             image-renderings returns: large, medium and small
;;; size        the name of the rendering shown
;;; offset      the cell of the rendering at the top-left of the view,
;;;             as a pair (ROW . COLUMN); negative when it is centred

(define-module (pip-tui tui-image)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-4)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui pip-color-names)
  #:use-module (pip-tui image)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui typecheck)
  #:export (draw-rendering

            <tui-image>
            tui-image?
            tui-image-new
            tui-image-rendering
            tui-image-set-rendering!

            <tui-image-viewer>
            tui-image-viewer?
            tui-image-viewer-new
            tui-image-viewer-renderings
            tui-image-viewer-set-renderings!
            tui-image-viewer-size
            tui-image-viewer-set-size!
            tui-image-viewer-offset
            tui-image-viewer-set-offset!
            tui-image-viewer-zoom!
            tui-image-viewer-view-coords))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define* (draw-rendering panel r y x height width
                         #:key (row 0) (column 0) (attr A_NORMAL)
                         (bg-color COLOR_INDEX_BLACK))
  "Draw the rendering R on PANEL, in the HEIGHT lines and WIDTH columns
from line Y, column X, with the cell at ROW and COLUMN of R at the
top-left.  Where there is no cell of R, it draws spaces in BG-COLOR."
  (let ((cols (rendering-columns r))
        (rows (rendering-rows r))
        (cps (rendering-codepoints r))
        (fgs (rendering-foreground r))
        (bgs (rendering-background r)))
    (do ((j 0 (1+ j))) ((>= j height))
      (let ((rr (+ row j)))
        ;; Each run of cells in the same colours is drawn at once.
        (let loop ((i 0))
          (when (< i width)
            (let* ((rc (+ column i))
                   (inside (and (< -1 rr rows) (< -1 rc cols)))
                   (k (and inside (+ rc (* rr cols))))
                   (fg (if inside (u8vector-ref fgs k) bg-color))
                   (bg (if inside (u8vector-ref bgs k) bg-color)))
              (let run ((n i) (chars '()))
                (let* ((rc (+ column n))
                       (in (and (< n width) (< -1 rr rows) (< -1 rc cols)))
                       (k (and in (+ rc (* rr cols)))))
                  (if (and (< n width)
                           (eq? in inside)
                           (or (not in)
                               (and (= (u8vector-ref fgs k) fg)
                                    (= (u8vector-ref bgs k) bg))))
                      (run (1+ n) (cons (if in
                                            (integer->char (u32vector-ref cps k))
                                            #\space)
                                        chars))
                      (begin
                        (attr-set! panel attr (color-indices-get-color-pair-index fg bg))
                        (addstr panel (list->string (reverse chars))
                                #:y (+ y j) #:x (+ x i))
                        (loop n))))))))))))

(define (border-size w)
  (if (eq? (widget-border-type w) 'border-none) 0 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tui-image

(define-class <tui-image> (<tui-widget>)
  (rendering #:init-keyword #:rendering #:init-value #f))

(define (tui-image? x)
  (is-a? x <tui-image>))

(define (check-rendering who r)
  (check-type who (lambda (r) (or (not r) (rendering? r))) r "a rendering or #f"))

(define (check-renderings who rs)
  (check-type who (lambda (rs) (and (list? rs)
                                    (every (lambda (e) (and (pair? e) (symbol? (car e))
                                                            (rendering? (cdr e))))
                                           rs)))
              rs "an alist of size names and renderings"))

(define (check-anchor who anchor)
  (check-type who (lambda (a) (or (not a) (and (pair? a) (exact-integer? (car a))
                                               (exact-integer? (cdr a)))))
              anchor "#f or a pair of exact integers (LINE . COLUMN)"))

(define (tui-image-new y x rendering . properties)
  "Create a widget that draws RENDERING with its top-left corner at line
Y, column X.  It is just big enough for the rendering, its border and
its padding, unless PROPERTIES give #:height or #:width.  PROPERTIES are
keywords and values, such as #:border-type 'border-light."
  (check-type "tui-image-new" rendering? rendering "a rendering")
  (let* ((b (* 2 (if (memq (get-keyword #:border-type properties 'border-none)
                           '(border-none))
                     0 1)))
         (h (+ (rendering-rows rendering) b
               (* 2 (get-keyword #:vertical-padding properties 0))))
         (w (+ (rendering-columns rendering) b
               (* 2 (get-keyword #:horizontal-padding properties 0)))))
    (apply make <tui-image> #:y y #:x x
           #:height (get-keyword #:height properties h)
           #:width (get-keyword #:width properties w)
           #:rendering rendering properties)))

(define-widget-property rendering tui-image-rendering tui-image-set-rendering!
  check-rendering)

(define (centring space size alignment)
  ;; Where something of SIZE starts in SPACE, aligned.
  (if (>= size space)
      0
      (case alignment
        ((left top) 0)
        ((right bottom) (- space size))
        (else (quotient (- space size) 2)))))

(define-method (widget-draw (w <tui-image>) coords)
  (let ((r (slot-ref w 'rendering)))
    (when (and r (not (coords-zero-area? coords)))
      (let* ((h (coords-get-height coords))
             (wd (coords-get-width coords))
             (dy (centring h (rendering-rows r) (widget-vertical-alignment w)))
             (dx (centring wd (rendering-columns r) (widget-horizontal-alignment w))))
        (draw-rendering (widget-panel w) r
                        (coords-get-start-y coords) (coords-get-start-x coords)
                        h wd
                        #:row (- dy) #:column (- dx)
                        #:attr (widget-attributes w)
                        #:bg-color (widget-bg-color w))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tui-image-viewer

(define size-order '(small medium large))

(define-class <tui-image-viewer> (<tui-widget>)
  (renderings #:init-keyword #:renderings #:init-value '())
  (size #:init-keyword #:size #:init-value #f)
  (offset #:init-value (cons 0 0))
  ;; While the image is dragged: (Y X ROW COLUMN MOVED?), where the
  ;; pointer was pressed and the offset was then.
  (drag #:init-value #f)
  (border-type #:init-keyword #:border-type #:init-value 'border-light))

(define (tui-image-viewer? x)
  (is-a? x <tui-image-viewer>))

(define (tui-image-viewer-new y x height width renderings . properties)
  "Create an image viewer of HEIGHT lines and WIDTH columns with its
top-left corner at line Y, column X, showing RENDERINGS, an alist of
size names and renderings as image-renderings returns.  It shows the
largest size that fits, or the smallest, unless PROPERTIES give #:size.
PROPERTIES are keywords and values, such as #:border-color."
  (check-renderings "tui-image-viewer-new" renderings)
  (apply make <tui-image-viewer> #:y y #:x x #:height height #:width width
         #:renderings renderings properties))

(define (sizes v)
  ;; The sizes the viewer has, smallest first.
  (let ((names (map car (slot-ref v 'renderings))))
    (append (filter (lambda (s) (memq s names)) size-order)
            (remove (lambda (s) (memq s size-order)) names))))

(define (current v)
  (assq-ref (slot-ref v 'renderings) (slot-ref v 'size)))

(define (tui-image-viewer-view-coords v)
  "Return the coords, relative to the viewer's panel, of the part that
shows the image: inside the frame, or above the size buttons if there
is no frame."
  (let ((c (widget-content-coords v)))
    (if (or (positive? (border-size v)) (coords-zero-area? c))
        c
        (coords-adjust c 0 0 -1 0))))

(define (view-size v)
  (let ((c (tui-image-viewer-view-coords v)))
    (if (coords-zero-area? c)
        (values 0 0)
        (values (coords-get-height c) (coords-get-width c)))))

(define (clamp-offset v off)
  "OFF, a pair (ROW . COLUMN), moved so that the view does not go past
the image, or centring an image smaller than the view."
  (let ((r (current v)))
    (if (not r)
        (cons 0 0)
        (call-with-values (lambda () (view-size v))
          (lambda (vh vw)
            (define (axis o size view)
              (if (<= size view)
                  (- (quotient (- view size) 2))
                  (max 0 (min (- size view) o))))
            (cons (axis (car off) (rendering-rows r) vh)
                  (axis (cdr off) (rendering-columns r) vw)))))))

(define (fitting-size v)
  ;; The largest size that fits the view, or the smallest.
  (call-with-values (lambda () (view-size v))
    (lambda (vh vw)
      (let ((fits (filter (lambda (s)
                            (let ((r (assq-ref (slot-ref v 'renderings) s)))
                              (and (<= (rendering-rows r) vh)
                                   (<= (rendering-columns r) vw))))
                          (sizes v))))
        (cond
         ((pair? fits) (last fits))
         ((pair? (sizes v)) (car (sizes v)))
         (else #f))))))

(define-method (widget-prepare! (v <tui-image-viewer>))
  (unless (assq (slot-ref v 'size) (slot-ref v 'renderings))
    (slot-set! v 'size (fitting-size v)))
  (slot-set! v 'offset (clamp-offset v (slot-ref v 'offset))))

(define (tui-image-viewer-renderings v) (slot-ref v 'renderings))

(define (tui-image-viewer-set-renderings! v renderings)
  "Show RENDERINGS instead, at the largest size that fits."
  (check-renderings "tui-image-viewer-set-renderings!" renderings)
  (slot-set! v 'renderings renderings)
  (slot-set! v 'size #f)
  (slot-set! v 'offset (cons 0 0))
  (widget-prepare! v)
  (widget-render! v))

(define (tui-image-viewer-size v) (slot-ref v 'size))
(define (tui-image-viewer-offset v) (slot-ref v 'offset))

(define (tui-image-viewer-set-offset! v row column)
  "Show the image with its cell at ROW and COLUMN at the top-left of the
view, as near as the image allows."
  (check-type "tui-image-viewer-set-offset!" exact-integer? row "an exact integer")
  (check-type "tui-image-viewer-set-offset!" exact-integer? column "an exact integer")
  (let ((off (clamp-offset v (cons row column))))
    (unless (equal? off (slot-ref v 'offset))
      (slot-set! v 'offset off)
      (widget-render! v))))

(define* (tui-image-viewer-set-size! v size #:optional anchor)
  "Show the rendering named SIZE.  The point of the image at ANCHOR, a
pair (LINE . COLUMN) in the view, stays where it is; by default, the
middle of the view."
  (check-anchor "tui-image-viewer-set-size!" anchor)
  (unless (assq size (slot-ref v 'renderings))
    (error "tui-image-viewer-set-size!: no rendering of size" size))
  (unless (eq? size (slot-ref v 'size))
    (call-with-values (lambda () (view-size v))
      (lambda (vh vw)
        (let* ((old (current v))
               (anchor (or anchor (cons (quotient vh 2) (quotient vw 2))))
               (off (slot-ref v 'offset))
               (new (assq-ref (slot-ref v 'renderings) size)))
          (define (axis o a old-size new-size)
            ;; The fraction of the image at the anchor, kept there.
            (let ((f (/ (+ o a 1/2) old-size)))
              (round (- (* f new-size) a 1/2))))
          (slot-set! v 'size size)
          (slot-set! v 'offset
                     (clamp-offset v (cons (axis (car off) (car anchor)
                                                 (rendering-rows old) (rendering-rows new))
                                           (axis (cdr off) (cdr anchor)
                                                 (rendering-columns old)
                                                 (rendering-columns new)))))
          (widget-render! v)
          (enqueue-symbolic-action 'image-zoom (list size v)))))))

(define* (tui-image-viewer-zoom! v steps #:optional anchor)
  "Show the size STEPS bigger, or smaller if STEPS is negative, as far
as there are sizes, keeping the point at ANCHOR as
tui-image-viewer-set-size! does.  Return #t if the size changed."
  (check-type "tui-image-viewer-zoom!" exact-integer? steps "an exact integer")
  (check-anchor "tui-image-viewer-zoom!" anchor)
  (let* ((ss (sizes v))
         (i (list-index (lambda (s) (eq? s (slot-ref v 'size))) ss)))
    (and i
         (let ((j (max 0 (min (1- (length ss)) (+ i steps)))))
           (and (not (= i j))
                (begin
                  (tui-image-viewer-set-size! v (list-ref ss j) anchor)
                  #t))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing the viewer

(define (size-label s)
  (string-append "[" (string (char-upcase (string-ref (symbol->string s) 0))) "]"))

(define (button-spans v)
  "Where the size buttons are, on the bottom line of the panel: a list
of (SIZE X WIDTH), or '() if they do not fit."
  (let* ((width (cadr (widget-size v)))
         (labels (map (lambda (s) (cons s (size-label s))) (sizes v)))
         (total (+ (apply + (map (lambda (l) (string-length (cdr l))) labels))
                   (max 0 (1- (length labels)))))
         (start (- width total 2)))
    (if (or (< start 1) (null? labels))
        '()
        (let loop ((ls labels) (x start) (acc '()))
          (if (null? ls)
              (reverse acc)
              (loop (cdr ls) (+ x 1 (string-length (cdar ls)))
                    (cons (list (caar ls) x (string-length (cdar ls))) acc)))))))

(define-method (widget-draw (v <tui-image-viewer>) coords)
  (let ((r (current v))
        (c (tui-image-viewer-view-coords v))
        (pan (widget-panel v)))
    (when (and r (not (coords-zero-area? c)))
      (draw-rendering pan r (coords-get-start-y c) (coords-get-start-x c)
                      (coords-get-height c) (coords-get-width c)
                      #:row (car (slot-ref v 'offset))
                      #:column (cdr (slot-ref v 'offset))
                      #:attr (widget-attributes v)
                      #:bg-color (widget-bg-color v)))
    (let ((y (1- (car (widget-size v))))
          (fg (or (and (widget-focused? v) (widget-focus-border-color v))
                  (widget-border-color v)))
          (bg (widget-bg-color v)))
      (for-each (lambda (span)
                  (let ((shown (eq? (car span) (slot-ref v 'size))))
                    ;; The size shown is in reverse.
                    (attr-set! pan (widget-attributes v)
                               (if shown
                                   (color-indices-get-color-pair-index bg fg)
                                   (color-indices-get-color-pair-index fg bg)))
                    (addstr pan (size-label (car span)) #:y y #:x (cadr span))))
                (button-spans v)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Viewer events

(define (in-view v y x)
  "The position (LINE . COLUMN) in the view of the screen position Y, X,
or #f if it is not in the view."
  (let ((pos (mouse-trafo (widget-panel v) y x #f))
        (c (tui-image-viewer-view-coords v)))
    (and pos (not (coords-zero-area? c))
         (let ((line (- (car pos) (coords-get-start-y c)))
               (col (- (cadr pos) (coords-get-start-x c))))
           (and (< -1 line (coords-get-height c))
                (< -1 col (coords-get-width c))
                (cons line col))))))

(define (button-at v y x)
  "The size whose button is at the screen position Y, X, or #f."
  (let ((pos (mouse-trafo (widget-panel v) y x #f)))
    (and pos
         (= (car pos) (1- (car (widget-size v))))
         (let ((span (find (lambda (s) (<= (cadr s) (cadr pos) (+ (cadr s) (caddr s) -1)))
                           (button-spans v))))
           (and span (car span))))))

(define (click-at! v at)
  "Send image-click for the point AT, a pair (LINE . COLUMN) in the
view, if it is on the image."
  (let* ((r (current v))
         (row (+ (car at) (car (slot-ref v 'offset))))
         (col (+ (cdr at) (cdr (slot-ref v 'offset)))))
    (when (and r (< -1 row (rendering-rows r)) (< -1 col (rendering-columns r)))
      (let ((px (rendering-cell->source r col row)))
        (enqueue-symbolic-action 'image-click (list (car px) (cdr px) v))))))

(define (handle-mouse v m)
  (let* ((x (second m))
         (y (third m))
         (b (fifth m))
         (drag (slot-ref v 'drag)))
    (cond
     ;; While dragging, every event moves the image, until the button
     ;; is let go: a release that has not moved it is a click.
     (drag
      (let ((dy (- y (first drag)))
            (dx (- x (second drag))))
        (if (logtest b BUTTON1_RELEASED)
            (begin
              (slot-set! v 'drag #f)
              (when (and (not (fifth drag)) (zero? dy) (zero? dx))
                (let ((at (in-view v y x)))
                  (when at (click-at! v at)))))
            (begin
              (unless (and (zero? dy) (zero? dx))
                (list-set! drag 4 #t))
              (tui-image-viewer-set-offset! v (- (third drag) dy) (- (fourth drag) dx))))
        #t))
     ((not (wenclose? (widget-panel v) y x)) #f)
     ((logtest b (logior BUTTON4_PRESSED BUTTON5_PRESSED))
      (tui-image-viewer-zoom! v (if (logtest b BUTTON4_PRESSED) 1 -1) (in-view v y x))
      #t)
     ((logtest b (logior BUTTON1_PRESSED BUTTON1_CLICKED))
      (enqueue-symbolic-action 'focus-request v)
      (let ((size (button-at v y x))
            (at (in-view v y x)))
        (cond
         (size (tui-image-viewer-set-size! v size))
         ((and at (logtest b BUTTON1_CLICKED)) (click-at! v at))
         (at (let ((off (slot-ref v 'offset)))
               (slot-set! v 'drag (list y x (car off) (cdr off) #f))))))
      #t)
     (else #f))))

(define (handle-key v c)
  (let ((off (slot-ref v 'offset)))
    (cond
     ((eqv? c KEY_UP) (tui-image-viewer-set-offset! v (1- (car off)) (cdr off)) #t)
     ((eqv? c KEY_DOWN) (tui-image-viewer-set-offset! v (1+ (car off)) (cdr off)) #t)
     ((eqv? c KEY_LEFT) (tui-image-viewer-set-offset! v (car off) (1- (cdr off))) #t)
     ((eqv? c KEY_RIGHT) (tui-image-viewer-set-offset! v (car off) (1+ (cdr off))) #t)
     ((memv c '(#\+ #\=)) (tui-image-viewer-zoom! v 1) #t)
     ((eqv? c #\-) (tui-image-viewer-zoom! v -1) #t)
     (else #f))))

(define-method (widget-handle-event (v <tui-image-viewer>) event)
  (cond
   ((widget-hidden? v) #f)
   ((kbd-event? event) (handle-key v (event-get-data event)))
   ((mouse-event? event) (handle-mouse v (event-get-data event)))
   (else (next-method))))
