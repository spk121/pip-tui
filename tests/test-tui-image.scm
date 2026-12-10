;;; Tests of (pip-tui tui-image): drawing renderings, and the image
;;; viewer's sizes, panning and clicks.  They need the piptui-image
;;; extension, and are skipped without it.
;;;
;;; The test image is 40 x 30 pixels of 20 x 10 cells, each cell a
;;; palette colour of its own, 16 + 20 * ROW + COLUMN, so that the
;;; colours on the screen tell which cell of the image is where.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
             (ncurses curses)
             (tests screen)
             (pip-tui image)
             (pip-tui tui-widget)
             (pip-tui tui-image))

(test-begin "tui-image")

(define (ti-index row col) (+ 16 (* 20 row) col))

(define (ti-cell-color row col)
  ;; The colour the cell is drawn in: the first entry of its colour
  ;; among the colours used, 16 to 255, as some are the same, such as
  ;; 16 and 232... none here, but the search is kept honest.
  (let ((rgb (palette-ref xterm-palette (ti-index row col))))
    (find (lambda (i) (equal? rgb (palette-ref xterm-palette i)))
          xterm-portable-colors)))

(define (ti-image)
  (let ((bv (make-bytevector (* 3 40 30))))
    (do ((y 0 (1+ y))) ((= y 30))
      (do ((x 0 (1+ x))) ((= x 40))
        (let ((rgb (palette-ref xterm-palette
                                (ti-index (quotient y 3) (quotient x 2)))))
          (for-each (lambda (c v) (bytevector-u8-set! bv (+ c (* 3 (+ x (* 40 y)))) v))
                    '(0 1 2) rgb))))
    (make-image 40 30 bv)))

(define (ti-renderings)
  ;; Large is the image, 20 x 10 cells; medium and small are smaller.
  (let ((img (ti-image)))
    (list (cons 'large (image->rendering img))
          (cons 'medium (image->rendering (image-resize img 20 15)
                                          #:source-size '(40 30)))
          (cons 'small (image->rendering (image-resize img 10 6)
                                         #:source-size '(40 30))))))

(define (ti-bg y x) (cadr (screen-colors y x)))

(define (ti-actions name)
  (filter (lambda (a) (eq? (car a) name)) (take-symbolic-actions!)))

(define (ti-run-tests)
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; tui-image

  (with-test-screen (14 30)
    (let* ((r (cdr (assq 'large (ti-renderings))))
           (w (tui-image-new 1 2 r #:border-type 'border-light)))
      (test-equal "tui-image-new is just big enough, frame and all" '(12 22)
        (widget-size w))
      (test-equal "the frame" "┌────────────────────┐" (string-trim-both (screen-line 1)))
      (test-equal "the image's first cell is inside it" (ti-cell-color 0 0) (ti-bg 2 3))
      (test-equal "and its last" (ti-cell-color 9 19) (ti-bg 11 22))))

  (with-test-screen (6 10)
    (let* ((white '(255 255 255)) (black '(0 0 0))
           (img (make-image 2 3 (u8-list->bytevector
                                 (append white black black black black black))))
           (w (tui-image-new 0 0 (image->rendering img))))
      (test-equal "a sextant character is drawn" "🬀" (screen-line 0))
      (test-equal "in its colours" '(231 16) (screen-colors 0 0))))

  (with-test-screen (14 30)
    (let* ((r (cdr (assq 'small (ti-renderings))))
           (w (tui-image-new 0 0 r #:height 6 #:width 9
                             #:horizontal-alignment 'center
                             #:vertical-alignment 'center
                             #:bg-color 1)))
      ;; Small is 5 x 2 cells, in 9 x 6.
      (test-equal "a smaller rendering is aligned in the space, on the background"
        '(1 1 1) (list (ti-bg 0 0) (ti-bg 2 1) (ti-bg 1 2)))
      (test-assert "the image starts two in and two down" (not (= 1 (ti-bg 2 2))))))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; tui-image-viewer
  ;;
  ;; At line 1, column 2, 10 x 18: the view is lines 2 to 9 and columns
  ;; 3 to 18, 8 x 16 cells.

  (with-test-screen (14 30)
    (let ((v (tui-image-viewer-new 1 2 10 18 (ti-renderings))))
      (take-symbolic-actions!)
      (test-eq "it shows the largest size that fits" 'medium (tui-image-viewer-size v))
      (test-equal "centred, as it is smaller than the view" '(-1 . -3)
        (tui-image-viewer-offset v))
      (test-assert "the size buttons are on the bottom of the frame"
        (string-contains (screen-line 10) "[S]─[M]─[L]─┘"))
      (test-equal "the size shown is in reverse" (reverse (screen-colors 10 7))
        (screen-colors 10 11))

      (click v 10 15)
      (test-eq "a click on [L] shows the large size" 'large (tui-image-viewer-size v))
      (test-equal "and says so" (list (list 'large v)) (map cdr (ti-actions 'image-zoom)))
      (test-equal "keeping the middle of the view in place" '(2 . 2)
        (tui-image-viewer-offset v))
      (test-equal "which is drawn" (ti-cell-color 2 2) (ti-bg 2 3))

      ;; Drag two columns left, then a line down.
      (click v 5 10 BUTTON1_PRESSED)
      (click v 5 8 REPORT_MOUSE_POSITION)
      (test-equal "a drag moves the image with the pointer" '(2 . 4)
        (tui-image-viewer-offset v))
      (click v 6 8 REPORT_MOUSE_POSITION)
      (click v 6 8 BUTTON1_RELEASED)
      (test-equal "both ways" '(1 . 4) (tui-image-viewer-offset v))
      (test-equal "and a drag is not a click" '() (ti-actions 'image-click))
      (click v 5 18 BUTTON1_PRESSED)
      (click v 5 29 REPORT_MOUSE_POSITION)
      (click v 5 29 BUTTON1_RELEASED)
      (test-equal "the image cannot be dragged past its edge" '(1 . 0)
        (tui-image-viewer-offset v))
      (tui-image-viewer-set-offset! v 1 4)

      (click v 2 3)
      (test-equal "a click names the pixel of the original image under it"
        (list (list 9 4 v)) (map cdr (ti-actions 'image-click)))
      (click v 3 4 BUTTON1_PRESSED)
      (click v 3 4 BUTTON1_RELEASED)
      (test-equal "and so does a press and release that do not move"
        (list (list 11 7 v)) (map cdr (ti-actions 'image-click)))

      (test-assert "the wheel down" (click v 5 10 BUTTON5_PRESSED))
      (test-eq "shows the next size down" 'medium (tui-image-viewer-size v))
      (click v 5 10 BUTTON4_PRESSED)
      (test-eq "and up" 'large (tui-image-viewer-size v))
      (click v 5 10 BUTTON4_PRESSED)
      (test-eq "as far as there are sizes" 'large (tui-image-viewer-size v))
      (test-assert "the wheel outside the viewer is not used"
        (not (click v 12 25 BUTTON5_PRESSED)))

      (tui-image-viewer-set-offset! v 1 4)
      (take-symbolic-actions!)
      (press v KEY_UP)
      (test-equal "an arrow key moves the view" '(0 . 4) (tui-image-viewer-offset v))
      (press v KEY_UP KEY_RIGHT)
      (test-equal "as far as the image goes" '(0 . 4) (tui-image-viewer-offset v))
      (press v #\-)
      (test-eq "- shows the next size down" 'medium (tui-image-viewer-size v))
      (press v #\+)
      (test-eq "+ the next up" 'large (tui-image-viewer-size v))

      (widget-hide! v)
      (test-assert "a hidden viewer takes no clicks" (not (click v 5 10)))))

  (with-test-screen (14 30)
    (let ((v (tui-image-viewer-new 0 0 12 30 (ti-renderings) #:size 'small)))
      (test-eq "#:size chooses the size" 'small (tui-image-viewer-size v))
      (tui-image-viewer-set-renderings! v (list (assq 'small (ti-renderings))))
      (test-eq "new renderings show at the largest size that fits" 'small
        (tui-image-viewer-size v))
      (test-assert "with a button for each size"
        (and (string-contains (screen-line 11) "[S]")
             (not (string-contains (screen-line 11) "[M]"))))))

  (with-test-screen (14 30)
    (let ((key (lambda (thunk)
                 (catch #t (lambda () (thunk) 'no-error)
                   (lambda (k . args) k))))
          (v (tui-image-viewer-new 0 0 12 30 (ti-renderings) #:size 'small)))
      (test-equal "zoom steps are integers" 'wrong-type-arg
        (key (lambda () (tui-image-viewer-zoom! v 0.5))))
      (test-eq "and the size is kept" 'small (tui-image-viewer-size v))
      (test-equal "an offset is of integers" 'wrong-type-arg
        (key (lambda () (tui-image-viewer-set-offset! v 0.5 0))))
      (test-equal "renderings are an alist of renderings" 'wrong-type-arg
        (key (lambda () (tui-image-viewer-set-renderings! v '(small)))))
      (test-equal "an image widget draws a rendering" 'wrong-type-arg
        (key (lambda () (tui-image-new 0 0 "picture")))))))

(if (image-available?)
    (ti-run-tests)
    (begin
      (test-skip 1)
      (test-assert "the image extension is not built" #f)))

(test-end "tui-image")
