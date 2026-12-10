;; The image widgets: on the left, a tui-image showing the small
;; rendering of a picture in a frame; on the right, an image viewer
;; that shows it at any of its three sizes.
;;
;; In the viewer, drag the picture to move it, turn the mouse wheel or
;; click [S], [M] or [L] to change its size, and click on it to see
;; which pixel of the picture is there.  With the keyboard focus, the
;; arrows move it and + and - change its size.  d turns dithering on
;; and off.  q quits.
;;
;; The picture is a map drawn here, 640 x 480, with a grid of lettered
;; squares, so that a click also names the square.  Give the name of a
;; PNG file to show that instead:
;;
;;   guile examples/tui-image-demo.scm photo.png
;;
;; It needs the image extension, built by `make` when libpng is
;; installed.

(use-modules (srfi srfi-1)
             (rnrs bytevectors)
             (ncurses curses)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-action)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             (pip-tui image)
             (pip-tui tui-image))

(unless (image-available?)
  (display "This demo needs the image extension: install libpng and run make.\n")
  (exit 1))

;;; The picture

(define (map-image)
  "A map, 640 x 480: islands in a sea, with a grid every 80 pixels."
  (let ((bv (make-bytevector (* 3 640 480)))
        (islands '((200 160 130 90) (470 300 120 140) (130 380 70 50) (540 90 60 40))))
    (define (land x y)
      ;; How far inside the islands the point is: above 1 is land.
      (fold (lambda (i best)
              (let ((dx (/ (- x (first i)) (third i)))
                    (dy (/ (- y (second i)) (fourth i))))
                (max best (- 1.3 (+ (* dx dx) (* dy dy))))))
            0 islands))
    (do ((y 0 (1+ y))) ((= y 480))
      (do ((x 0 (1+ x))) ((= x 640))
        (let* ((l (land x y))
               (rgb (cond
                     ((or (zero? (modulo x 80)) (zero? (modulo y 80))) '(230 230 200))
                     ((> l 0.9) '(110 80 40))      ; hills
                     ((> l 0.45) '(60 140 50))     ; grass
                     ((> l 0.3) '(220 200 130))    ; beach
                     (else (let ((d (inexact->exact (round (* 120 l)))))
                             (list 20 (+ 60 d) (+ 140 d))))))) ; sea
          (for-each (lambda (c v) (bytevector-u8-set! bv (+ c (* 3 (+ x (* 640 y)))) v))
                    '(0 1 2) rgb))))
    (make-image 640 480 bv)))

(define png (and (> (length (command-line)) 1) (cadr (command-line))))
(define picture (if png (load-png png) (map-image)))
(define renderings (image-renderings picture))
(define dithered #f)                    ; made when first asked for
(define dither? #f)

(define (square x y)
  ;; The grid square of the map at X, Y, such as "B3".
  (string (integer->char (+ (char->integer #\A) (quotient x 80)))
          (integer->char (+ (char->integer #\1) (quotient y 80)))))

;;; The screen

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)
(mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION))
(display "\x1b[?1003h")
(force-output)

(define small
  (tui-image-new 1 1 (assq-ref renderings 'small) #:border-type 'border-light))

(define small-width (cadr (widget-size small)))

(define caption
  (tui-label-new 0 0 1 1 #:text "tui-image: small"
                 #:layout (lambda (lines cols)
                            (list (+ 1 (car (widget-size small))) 1 1 small-width))))

(define viewer
  (tui-image-viewer-new 0 0 1 1 renderings
                        #:border-color COLOR_INDEX_PIPGREEN4
                        #:focus-border-color COLOR_INDEX_PIPLIGHTGREEN1
                        #:layout (lambda (lines cols)
                                   (list 1 (+ small-width 2)
                                         (- lines 5) (- cols small-width 3)))))

(define status
  (tui-label-new 0 0 1 1
                 #:text "Drag the picture, turn the wheel, or click on it.  d dithers, q quits."
                 #:border-type 'border-light
                 #:border-color COLOR_INDEX_PIPGREEN4
                 #:horizontal-padding 1
                 #:layout (lambda (lines cols) (list (- lines 4) 1 3 (- cols 2)))))

(define amap (action-map-new '()))
(for-each (lambda (w) (action-map-add-action! amap (widget-action-handler) w))
          (list small caption viewer status))
(action-map-add-focusable! amap viewer)
(action-map-set-focus! amap viewer)

(define (say! fmt . args)
  (tui-label-set-text! status (apply format #f fmt args)))

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (cond
                [(and (kbd-event? event) (eqv? (event-get-data event) #\q))
                 (enqueue-symbolic-action 'main-loop-break #f)]
                [(and (kbd-event? event) (eqv? (event-get-data event) #\d))
                 (set! dither? (not dither?))
                 (when (and dither? (not dithered))
                   (set! dithered (image-renderings picture #:dither? #t)))
                 ;; Same sizes either way, so keep the size and place shown.
                 (let ([size (tui-image-viewer-size viewer)]
                       [off (tui-image-viewer-offset viewer)])
                   (tui-image-viewer-set-renderings! viewer
                                                     (if dither? dithered renderings))
                   (tui-image-viewer-set-size! viewer size)
                   (tui-image-viewer-set-offset! viewer (car off) (cdr off)))
                 (say! "Dithering ~a." (if dither? "on" "off"))]
                [(symbolic-event? event)
                 (let ([data (event-get-data event)])
                   (case (car data)
                     [(image-click)
                      (let ([x (cadr data)] [y (caddr data)])
                        (if png
                            (say! "Clicked pixel ~a, ~a." x y)
                            (say! "Clicked pixel ~a, ~a: square ~a." x y (square x y))))]
                     [(image-zoom)
                      (say! "Showing the ~a size." (cadr data))]))])
               #f)
             #f)
 #f)

(main-loop amap)
(display "\x1b[?1003l")
(force-output)
(endwin)
