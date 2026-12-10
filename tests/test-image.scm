;;; Tests of (pip-tui image): loading PNGs, shrinking, and rendering in
;;; sextant characters.  They need the piptui-image extension, and are
;;; skipped without it.
;;;
;;; The search for each cell's colours is checked against a search of
;;; every pair of colours and every one of the 64 patterns, with a small
;;; palette, and against a search of every pair with the whole xterm
;;; palette.

(use-modules (srfi srfi-1)
             (srfi srfi-4)
             (srfi srfi-64)
             (rnrs bytevectors)
             (pip-tui image))

(test-begin "image")

(define img-dir (string-append tests-dir "/images"))
(define (img-file name) (string-append img-dir "/" name))

(define (solid w h rgb)
  "An image of W x H, every pixel RGB."
  (let ((bv (make-bytevector (* 3 w h))))
    (do ((i 0 (1+ i))) ((= i (* w h)))
      (for-each (lambda (c v) (bytevector-u8-set! bv (+ c (* 3 i)) v))
                '(0 1 2) rgb))
    (make-image w h bv)))

(define (image-of w h pixels)
  "An image of W x H from PIXELS, a list of RGB lists, across then down."
  (make-image w h (u8-list->bytevector (concatenate pixels))))

;; Looked up when called, since the extension that defines it may not
;; be built.
(define (distance2 a b) ((@@ (pip-tui image) %color-distance2) a b))

;; The pattern of a sextant character: bit K is pixel K of the cell,
;; across then down, set where the foreground shows.
(define (char-pattern cp)
  (cond
   ((= cp #x20) 0)
   ((= cp #x258C) 21)
   (else (let* ((o (+ 1 (- cp #x1FB00)))
                (o (if (>= o 21) (1+ o) o))
                (o (if (>= o 42) (1+ o) o)))
           o))))

(define (cell-pixels image col row)
  "The six pixels of a cell, across then down, the edges repeated."
  (map (lambda (k)
         (image-ref image
                    (min (1- (image-width image)) (+ (* 2 col) (logand k 1)))
                    (min (1- (image-height image)) (+ (* 3 row) (ash k -1)))))
       (iota 6)))

(define (cell-error image r palette col row)
  "The error of the rendering R's choice for a cell."
  (let* ((cell (rendering-ref r col row))
         (pattern (char-pattern (char->integer (car cell)))))
    (apply + (map (lambda (px k)
                    (distance2 px (palette-ref palette
                                               (if (logbit? k pattern)
                                                   (cadr cell)
                                                   (caddr cell)))))
                  (cell-pixels image col row)
                  (iota 6)))))

(define (best-error-by-patterns pixels palette n)
  "The least error over every pair of the N colours and every pattern."
  (let* ((d (map (lambda (px)
                   (list->vector (map (lambda (c) (distance2 px (palette-ref palette c)))
                                      (iota n))))
                 pixels)))
    (let loop-pairs ((pairs (append-map (lambda (a) (map (lambda (b) (cons a b)) (iota n)))
                                        (iota n)))
                     (best +inf.0))
      (if (null? pairs)
          best
          (let ((a (caar pairs)) (b (cdar pairs)))
            (loop-pairs
             (cdr pairs)
             (fold (lambda (pattern best)
                     (min best
                          (apply + (map (lambda (dk k)
                                          (vector-ref dk (if (logbit? k pattern) a b)))
                                        d (iota 6)))))
                   best (iota 64))))))))

(define (best-error-by-pairs pixels palette colors)
  "The least error over every pair of COLORS, a list of palette indices,
each pixel taking the nearer of the two."
  (let* ((n (length colors))
         (d (map (lambda (px)
                   (list->vector (map (lambda (c) (distance2 px (palette-ref palette c)))
                                      colors)))
                 pixels)))
    (let loop ((a 0) (b 0) (best +inf.0))
      (cond
       ((= a n) best)
       ((= b n) (loop (1+ a) (1+ a) best))
       (else
        (loop a (1+ b)
              (min best (apply + (map (lambda (dk)
                                        (min (vector-ref dk a) (vector-ref dk b)))
                                      d)))))))))

(define (random-image w h state)
  (image-of w h (map (lambda (i) (list (random 256 state) (random 256 state)
                                       (random 256 state)))
                     (iota (* w h)))))

(define (run-tests)
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Loading

  (let ((img (load-png (img-file "rgb.png"))))
    (test-equal "load-png: the size" '(3 2) (list (image-width img) (image-height img)))
    (test-equal "the pixels, as RGB"
      '((255 0 0) (0 255 0) (0 0 255) (255 255 255) (10 20 30) (128 64 32))
      (map (lambda (i) (image-ref img (modulo i 3) (quotient i 3))) (iota 6))))
  (test-equal "a palette image is read as RGB"
    (image-pixels (load-png (img-file "rgb.png")))
    (image-pixels (load-png (img-file "palette.png"))))
  (test-equal "so is a grey one"
    '((0 0 0) (85 85 85) (170 170 170) (255 255 255))
    (let ((img (load-png (img-file "gray.png"))))
      (map (lambda (i) (image-ref img (modulo i 2) (quotient i 2))) (iota 4))))
  (test-equal "transparency is not handled: alpha is composed onto black"
    '((255 0 0) (0 0 0))
    (let ((img (load-png (img-file "alpha.png"))))
      (list (image-ref img 0 0) (image-ref img 1 0))))
  (test-error "a file that is not there is an error" #t
    (load-png (img-file "missing.png")))
  (test-error "so is one that is not a PNG" #t
    (load-png (string-append tests-dir "/test-image.scm")))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Shrinking

  (define (size img) (list (image-width img) (image-height img)))
  (test-equal "image-fit keeps the aspect ratio, to the width"
    '(320 240) (size (image-fit (solid 640 480 '(0 0 0)) 320 240)))
  (test-equal "or to the height" '(180 240) (size (image-fit (solid 480 640 '(0 0 0)) 320 240)))
  (test-equal "a wide image" '(320 1) (size (image-fit (solid 3000 2 '(0 0 0)) 320 240)))
  (let ((small (solid 50 40 '(1 2 3))))
    (test-eq "an image that fits is not enlarged" small (image-fit small 320 240)))
  (test-equal "#:pixel-aspect 3/4 squashes the height by a quarter"
    '(320 180) (size (image-fit (solid 640 480 '(0 0 0)) 320 240 #:pixel-aspect 3/4)))
  (test-equal "even when that leaves the width short of the box"
    '(240 240) (size (image-fit (solid 480 640 '(0 0 0)) 320 240 #:pixel-aspect 3/4)))
  (test-equal "an image that fits is squashed but not enlarged"
    '(50 30) (size (image-fit (solid 50 40 '(0 0 0)) 320 240 #:pixel-aspect 3/4)))
  (test-equal "an inexact pixel aspect gives exact sizes"
    '(320 180) (size (image-fit (solid 640 480 '(0 0 0)) 320 240 #:pixel-aspect 0.75)))
  (test-equal "a colour is kept" '(10 200 30)
    (image-ref (image-resize (solid 7 5 '(10 200 30)) 3 2) 1 1))
  (test-equal "pixels are averaged in linear light: black and white make 188"
    '(188 188 188)
    (image-ref (image-resize (image-of 2 1 '((0 0 0) (255 255 255))) 1 1) 0 0))
  (test-equal "by the area each covers" '(156 156 156)
    ;; A third white: 1/3 in linear light.
    (image-ref (image-resize (image-of 3 1 '((0 0 0) (255 255 255) (0 0 0))) 1 1) 0 0))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; The palette

  (test-equal "the xterm palette has 256 colours" 768 (bytevector-length xterm-palette))
  (test-equal "the system colours are xterm's"
    '((0 0 0) (205 0 0) (0 0 238) (229 229 229) (127 127 127) (92 92 255) (255 255 255))
    (map (lambda (i) (palette-ref xterm-palette i)) '(0 1 4 7 8 12 15)))
  (test-equal "the colour cube"
    '((0 0 0) (0 0 255) (95 135 175) (255 0 0) (255 255 255))
    (map (lambda (i) (palette-ref xterm-palette i)) '(16 21 67 196 231)))
  (test-equal "the greys" '((8 8 8) (238 238 238))
    (map (lambda (i) (palette-ref xterm-palette i)) '(232 255)))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Rendering

  (let ((r (image->rendering (solid 4 6 '(0 0 255)))))
    (test-equal "a cell is 2 pixels across and 3 down" '(2 2)
      (list (rendering-columns r) (rendering-rows r)))
    (test-equal "a cell of one palette colour is a space in that colour"
      (list #\space 21 21) (rendering-ref r 1 1)))
  (test-equal "the edges repeat to fill a cell" '(2 2)
    (let ((r (image->rendering (solid 3 4 '(0 0 0)))))
      (list (rendering-columns r) (rendering-rows r))))
  (let ((w '(255 255 255)) (k '(0 0 0)))
    (test-equal "the top-left pixel is sextant 1, in the foreground"
      ;; White and black are colours 231 and 16: 15 and 0 are the same,
      ;; but terminal themes change them, so they are not used.
      (list #\x1FB00 231 16)
      (rendering-ref (image->rendering (image-of 2 3 (list w k k k k k))) 0 0))
    (test-equal "the bottom-right pixel is sextant 6"
      (list #\x1FB1E 231 16)
      (rendering-ref (image->rendering (image-of 2 3 (list k k k k k w))) 0 0))
    (test-equal "a left column is U+258C"
      (list #\x258C 231 16)
      (rendering-ref (image->rendering (image-of 2 3 (list w k w k w k))) 0 0))
    (test-equal "and so is a right column, with the colours swapped"
      (list #\x258C 16 231)
      (rendering-ref (image->rendering (image-of 2 3 (list k w k w k w))) 0 0)))

  (let* ((state (seed->random-state 54))
         (img (random-image 40 30 state))
         (r (image->rendering img)))
    (test-assert "every character is a sextant, U+258C or a space"
      (every (lambda (cp) (or (<= #x1FB00 cp #x1FB3B) (= cp #x258C) (= cp #x20)))
             (u32vector->list (rendering-codepoints r))))
    (test-assert "the cell vectors are as long as there are cells"
      (= (* 20 10)
         (u32vector-length (rendering-codepoints r))
         (u8vector-length (rendering-foreground r))
         (u8vector-length (rendering-background r)))))

  ;; The least error, against searches done here.
  (let* ((state (seed->random-state 1))
         (palette (u8-list->bytevector
                   (append-map (lambda (i) (list (random 256 state) (random 256 state)
                                                 (random 256 state)))
                               (iota 6))))
         (img (random-image 8 9 state))
         (r (image->rendering img #:palette palette)))
    (test-assert "with a small palette, the least error of every pair and pattern"
      (every (lambda (cell)
               (let ((col (car cell)) (row (cdr cell)))
                 (< (abs (- (cell-error img r palette col row)
                            (best-error-by-patterns (cell-pixels img col row) palette 6)))
                    1e-6)))
             (append-map (lambda (row) (map (lambda (col) (cons col row)) (iota 4)))
                         (iota 3)))))
  (let* ((state (seed->random-state 2))
         (img (random-image 6 3 state))
         (r (image->rendering img)))
    (test-assert "with the xterm palette, the least error of every pair"
      (every (lambda (col)
               (< (abs (- (cell-error img r xterm-palette col 0)
                          (best-error-by-pairs (cell-pixels img col 0) xterm-palette
                                              xterm-portable-colors)))
                  1e-6))
             (iota 3))))
  (test-equal "a palette of one colour"
    (list #\space 0 0)
    (rendering-ref (image->rendering (solid 2 3 '(9 9 9)) #:palette (u8-list->bytevector '(1 2 3)))
                   0 0))
  (let ((w '(255 255 255)) (k '(0 0 0)))
    (test-equal "with #:colors #f, every colour of the palette is used"
      (list #\x1FB00 15 0)
      (rendering-ref (image->rendering (image-of 2 3 (list w k k k k k)) #:colors #f)
                     0 0))
    (test-equal "#:colors limits the colours to those"
      (list #\x1FB00 15 1)
      (rendering-ref (image->rendering (image-of 2 3 (list w k k k k k)) #:colors '(1 15))
                     0 0)))
  (test-assert "by default, no system colour is used"
    (let ((r (image->rendering (random-image 20 12 (seed->random-state 3)))))
      (every (lambda (c) (>= c 16))
             (append (u8vector->list (rendering-foreground r))
                     (u8vector->list (rendering-background r))))))
  (test-error "a colour to use is in the palette" #t
    (image->rendering (solid 2 3 '(0 0 0)) #:palette (u8-list->bytevector '(1 2 3))
                      #:colors '(1)))
  (test-error "and #:colors is a list of indices" #t
    (image->rendering (solid 2 3 '(0 0 0)) #:colors '()))
  ;; Dithering.
  (let ()
    (define (srgb->linear v)
      (let ((c (/ v 255.)))
        (if (<= c 0.04045) (/ c 12.92) (expt (/ (+ c 0.055) 1.055) 2.4))))
    (define (shown-pixels img r)
      ;; The colour each pixel of IMG is shown in by R.
      (append-map
       (lambda (y)
         (map (lambda (x)
                (let* ((cell (rendering-ref r (quotient x 2) (quotient y 3)))
                       (k (+ (logand x 1) (* 2 (remainder y 3))))
                       (p (char-pattern (char->integer (car cell)))))
                  (palette-ref xterm-palette (if (logbit? k p) (cadr cell) (caddr cell)))))
              (iota (image-width img))))
       (iota (image-height img))))
    (define (mean-linear-blue img r)
      (let ((px (shown-pixels img r)))
        (/ (apply + (map (lambda (rgb) (srgb->linear (caddr rgb))) px))
           (length px))))
    (let ((img (solid 6 6 '(95 135 175))))
      (test-equal "a colour of the palette is drawn the same, dithered or not"
        (rendering-codepoints (image->rendering img))
        (rendering-codepoints (image->rendering img #:dither? #t))))
    ;; Blue 60 is between the palette's 0 and 95: one of them is drawn
    ;; everywhere, but dithered, a mix of them that is as bright.
    (let* ((img (solid 30 30 '(0 0 60)))
           (want (srgb->linear 60))
           (plain (mean-linear-blue img (image->rendering img)))
           (dithered (mean-linear-blue img (image->rendering img #:dither? #t))))
      (test-assert "undithered, a colour between the palette's is off"
        (> (abs (- plain want)) 0.01))
      (test-assert "dithered, it averages out"
        (< (abs (- dithered want)) 0.002)))
    (for-each
     (lambda (size)
       (let* ((img (solid (car size) (cadr size) '(128 128 128)))
              (r (image->rendering img #:colors '(16 231) #:dither? #t)))
         (test-assert (format #f "black and white dithering preserves brightness at ~ax~a"
                              (car size) (cadr size))
           (< (abs (- (mean-linear-blue img r) (srgb->linear 128))) 0.03))))
     '((60 60) (61 61) (61 60) (60 61) (1 90) (90 1)))
    (test-equal "an image of odd size is dithered, edges and all" '(3 3)
      (let ((r (image->rendering (random-image 5 7 (seed->random-state 4)) #:dither? #t)))
        (list (rendering-columns r) (rendering-rows r))))
    (test-equal "image-renderings dithers too" '(large medium small)
      (map car (image-renderings (solid 64 48 '(0 0 60)) #:dither? #t))))

  (test-error "a palette must be RGB triples" #t
    (image->rendering (solid 2 3 '(0 0 0)) #:palette (u8-list->bytevector '(1 2))))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; The three renderings

  (let ((rs (image-renderings (solid 640 480 '(0 95 0)))))
    (test-equal "image-renderings: large, medium and small"
      '(large medium small) (map car rs))
    (test-equal "of the image fitted to 320x240, 160x120 and 80x60, squashed for 1:2 cells"
      ;; 320 x 180, 160 x 90 and 80 x 45 pixels.
      '((160 60) (80 30) (40 15))
      (map (lambda (r) (list (rendering-columns (cdr r)) (rendering-rows (cdr r)))) rs))
    (test-equal "#:cell-aspect 2/3 makes square pixels, and does not squash"
      '((160 80) (80 40) (40 20))
      (map (lambda (r) (list (rendering-columns (cdr r)) (rendering-rows (cdr r))))
           (image-renderings (solid 640 480 '(0 95 0)) #:cell-aspect 2/3)))
    (test-equal "each from the image" (list #\space 22 22)
      (rendering-ref (assq-ref rs 'small) 5 5))
    (let ((small (assq-ref rs 'small)))
      (test-equal "a rendering knows its size in pixels, and its source's"
        '(80 45 640 480)
        (list (rendering-width small) (rendering-height small)
              (rendering-source-width small) (rendering-source-height small)))
      ;; A cell is 2 x 3 pixels of 8 x 32/3 of the source.
      (test-equal "a cell maps back to the source pixel at its middle" '(8 . 16)
        (rendering-cell->source small 0 0))
      (test-equal "the last cell" '(632 . 464)
        (rendering-cell->source small 39 14))))
  (let ((r (image->rendering (solid 6 6 '(0 0 0)))))
    (test-equal "unshrunk, a rendering is its own source" '(5 . 4)
      (rendering-cell->source r 2 1)))

  ;; The extension's procedures check their arguments.
  (let ((resize (@@ (pip-tui image) %image-resize))
        (sextants (@@ (pip-tui image) %image->sextants))
        (load (@@ (pip-tui image) %load-png))
        (bv (make-bytevector 12 0)))
    (test-error "%image-resize takes a bytevector" #t (resize "pixels" 2 2 1 1))
    (test-error "and enough of it" #t (resize bv 3 3 1 1))
    (test-error "%image->sextants takes a bytevector" #t (sextants 'x 2 2 bv))
    (test-error "and a palette that is one" #t (sextants bv 2 2 #(0 0 0)))
    (test-error "%load-png takes a string" #t (load 42))
    (test-error "with no NUL" #t (load "x.png\x00y"))
    (test-error "a colour is a list of three bytes" #t (distance2 '(1 2 3 4) '(1 2 3)))
    (test-assert "%image->sextants of a 1 x 1 image is one cell"
      (equal? '(1 1) (list-head (sextants (make-bytevector 3 0) 1 1 (make-bytevector 3 0)) 2))))

  ;; So do the public ones.
  (let ((img (image-of 2 2 '((1 1 1) (2 2 2) (3 3 3) (4 4 4))))
        (key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))))
    (test-equal "image-ref: a column past the edge is out of range" 'out-of-range
      (key (lambda () (image-ref img 2 0))))
    (test-equal "image-ref: so is a negative one" 'out-of-range
      (key (lambda () (image-ref img -1 1))))
    (test-equal "palette-ref: past the palette" 'out-of-range
      (key (lambda () (palette-ref (make-bytevector 6 0) 2))))
    (test-equal "image-fit: a negative size" 'out-of-range
      (key (lambda () (image-fit img -10 10))))
    (test-equal "image-resize: takes an image" 'wrong-type-arg
      (key (lambda () (image-resize "img" 1 1))))
    (let ((r (image->rendering img)))
      (test-equal "rendering-ref: a column past the edge" 'out-of-range
        (key (lambda () (rendering-ref r 1 0))))
      (test-equal "rendering-cell->source: a row past the edge" 'out-of-range
        (key (lambda () (rendering-cell->source r 0 1)))))
    (test-equal "image->rendering: the source size is two integers" 'wrong-type-arg
      (key (lambda () (image->rendering img #:source-size '(1)))))))

(if (image-available?)
    (run-tests)
    (begin
      (test-skip 1)
      (test-assert "the image extension is not built" #f)))

(test-end "image")
