;;; (pip-tui image) -- PNG images drawn with sextant block characters

;;; An image is a width, a height and its pixels: a bytevector of 8-bit
;;; RGB, three bytes a pixel, across and then down.  Transparency is
;;; not handled: a PNG's alpha channel is dropped.
;;;
;;;   (define img (load-png "gaucho.png"))
;;;   (image-width img)                     ; => 640
;;;   (image-fit img 320 240)               ; shrunk to fit 320 x 240
;;;
;;; A rendering draws an image with the block sextant characters,
;;; U+1FB00 to U+1FB3B, each a character cell of 2 x 3 pixels in two
;;; colours, a foreground and a background, from a palette of up to 256;
;;; by default the 256 colours of xterm, of which it uses only 16 to
;;; 255: terminals change colours 0 to 15 to suit their themes, and
;;; every one of them has a near match among the rest.  For each cell, it chooses the
;;; pair of colours, and which pixels show which, with the least error:
;;; the sum over the six pixels of the square of the CIE76 distance
;;; between the pixel and the colour that shows it.
;;;
;;; A rendering has a size in cells, (rendering-columns R) by
;;; (rendering-rows R), and three vectors, each with a value for every
;;; cell, across and then down: (rendering-codepoints R), a u32vector
;;; of Unicode code points, and (rendering-foreground R) and
;;; (rendering-background R), u8vectors of palette indices.
;;; (rendering-cell->source R COLUMN ROW) maps a cell back to a pixel of
;;; the image before it was shrunk, for using a picture as a map.  The
;;; foreground shows at most three of a cell's six pixels.  As well as
;;; the sextants, it uses U+258C for a cell whose left column is one
;;; colour and right column another, and a space for a cell of one
;;; colour, whose foreground and background are both that colour.
;;;
;;; (image-renderings IMAGE) makes three, of the image shrunk to fit
;;; 320 x 240, 160 x 120 and 80 x 60 pixels; in cells, 160 x 80, 80 x 40
;;; and 40 x 20 at most, and squashed as below:
;;;
;;;   (define r (image-renderings (load-png "gaucho.png")))
;;;   (rendering-columns (assq-ref r 'small))
;;;
;;; A sextant pixel is not square: a character cell twice as tall as it
;;; is wide makes each of its 2 x 3 pixels 3 wide and 4 tall.  So, to
;;; look right on the screen, the image is squashed as it is shrunk,
;;; its height reduced more than its width by that shape: a 640 x 480
;;; picture fits 320 x 240 as 320 x 180 pixels, 160 x 60 cells.  The
;;; shape of a cell is #:cell-aspect, its width over its height, 1/2 by
;;; default; with 2/3, a pixel is square and nothing is squashed.
;;;
;;; An image is never enlarged: one smaller than a size is rendered at
;;; its own size, squashed.

(define-module (pip-tui image)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-4)
  #:use-module (srfi srfi-9)
  #:use-module (rnrs bytevectors)
  #:use-module (pip-tui typecheck)
  #:export (image-available?
            make-image
            image?
            image-width
            image-height
            image-pixels
            image-ref
            load-png
            image-resize
            image-fit

            xterm-palette
            xterm-portable-colors
            palette-ref

            rendering?
            rendering-columns
            rendering-rows
            rendering-codepoints
            rendering-foreground
            rendering-background
            rendering-ref
            rendering-width
            rendering-height
            rendering-source-width
            rendering-source-height
            rendering-cell->source
            image->rendering
            image-renderings
            rendering-sizes))

(define image-available?
  (let ((loaded? (catch #t
                   (lambda ()
                     (load-extension "piptui-image" "pip_image_init")
                     #t)
                   (lambda args #f))))
    (lambda ()
      "Return #t if the image extension is loaded, without which
nothing can be loaded or rendered."
      loaded?)))

(define this-module (current-module))

(define (engine name)
  (if (image-available?)
      (module-ref this-module name)
      (lambda args
        (error "pip-tui was built without the image extension (libpng)"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Images

(define-record-type <image>
  (%make-image width height pixels)
  image?
  (width image-width)
  (height image-height)
  (pixels image-pixels))

(define (make-image width height pixels)
  "Make an image of WIDTH x HEIGHT from PIXELS, a bytevector of 8-bit
RGB, across and then down."
  (unless (and (exact-integer? width) (positive? width)
               (exact-integer? height) (positive? height))
    (error "make-image: the size must be positive integers:" width height))
  (unless (and (bytevector? pixels)
               (= (bytevector-length pixels) (* 3 width height)))
    (error "make-image: the pixels must be a bytevector of WIDTH x HEIGHT x 3 bytes"))
  (%make-image width height pixels))

(define (image-ref image x y)
  "Return the colour of the pixel of IMAGE at X, Y as a list of red,
green and blue, from 0 to 255."
  (check-type "image-ref" image? image "an image")
  (check-type "image-ref" exact-integer? x "an exact integer")
  (check-type "image-ref" exact-integer? y "an exact integer")
  (check-range "image-ref" (lambda (x) (< -1 x (image-width image))) x
               "a column of the image")
  (check-range "image-ref" (lambda (y) (< -1 y (image-height image))) y
               "a row of the image")
  (let ((i (* 3 (+ x (* y (image-width image))))))
    (list (bytevector-u8-ref (image-pixels image) i)
          (bytevector-u8-ref (image-pixels image) (+ i 1))
          (bytevector-u8-ref (image-pixels image) (+ i 2)))))

(define (load-png filename)
  "Load the PNG file FILENAME as an image.  Any bit depth and colour
type will do; an alpha channel is dropped."
  (apply %make-image ((engine '%load-png) filename)))

(define (image-resize image width height)
  "Return IMAGE resized to WIDTH x HEIGHT.  Each new pixel is the
average, in linear light, of the area of the old image it covers."
  (check-type "image-resize" image? image "an image")
  (check-type "image-resize" exact-positive-integer? width
              "a positive exact integer")
  (check-type "image-resize" exact-positive-integer? height
              "a positive exact integer")
  (if (and (= width (image-width image)) (= height (image-height image)))
      image
      (%make-image width height
                   ((engine '%image-resize) (image-pixels image)
                    (image-width image) (image-height image)
                    width height))))

(define* (image-fit image max-width max-height #:key (pixel-aspect 1))
  "Return IMAGE shrunk, keeping its aspect ratio, to be no wider than
MAX-WIDTH and no taller than MAX-HEIGHT, or IMAGE itself if it fits and
is not squashed.  PIXEL-ASPECT is the width over the height of each
pixel where the result is shown: below 1, the height is reduced more
than the width, so that the picture keeps its shape there."
  (check-type "image-fit" image? image "an image")
  (check-type "image-fit" real? max-width "a real number")
  (check-range "image-fit" positive? max-width "positive")
  (check-type "image-fit" real? max-height "a real number")
  (check-range "image-fit" positive? max-height "positive")
  (check-type "image-fit" real? pixel-aspect "a real number")
  (check-range "image-fit" positive? pixel-aspect "positive")
  (let* ((w (image-width image))
         ;; The height in pixels of that shape that shows the image.
         (h (* (image-height image) pixel-aspect))
         (scale (min 1 (/ max-width w) (/ max-height h))))
    (image-resize image
                  ;; image-resize takes exact integers.
                  (inexact->exact (round (max 1 (min max-width (* w scale)))))
                  (inexact->exact (round (max 1 (min max-height (* h scale))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The xterm palette

(define xterm-palette
  ;; The 16 system colours as xterm sets them by default, the 6 x 6 x 6
  ;; colour cube, and the 24 greys: RGB triples in a bytevector.
  (let ((bv (make-bytevector (* 3 256) 0))
        (system '(#x000000 #xcd0000 #x00cd00 #xcdcd00
                  #x0000ee #xcd00cd #x00cdcd #xe5e5e5
                  #x7f7f7f #xff0000 #x00ff00 #xffff00
                  #x5c5cff #xff00ff #x00ffff #xffffff))
        (level (lambda (i) (if (zero? i) 0 (+ 55 (* 40 i))))))
    (define (put! i r g b)
      (bytevector-u8-set! bv (* 3 i) r)
      (bytevector-u8-set! bv (+ 1 (* 3 i)) g)
      (bytevector-u8-set! bv (+ 2 (* 3 i)) b))
    (for-each (lambda (c i)
                (put! i (ash c -16) (logand #xff (ash c -8)) (logand #xff c)))
              system (iota 16))
    (do ((i 0 (1+ i))) ((= i 216))
      (put! (+ 16 i)
            (level (quotient i 36))
            (level (modulo (quotient i 6) 6))
            (level (modulo i 6))))
    (do ((i 0 (1+ i))) ((= i 24))
      (let ((g (+ 8 (* 10 i))))
        (put! (+ 232 i) g g g)))
    bv))

(define xterm-portable-colors
  ;; The colours of the xterm palette that every terminal shows as xterm
  ;; does: the colour cube and the greys, but not the 16 system colours,
  ;; which themes change.
  (iota 240 16))

(define (palette-ref palette i)
  "Return colour I of PALETTE, a bytevector of RGB triples, as a list
of red, green and blue."
  (check-type "palette-ref" bytevector? palette "a bytevector")
  (check-type "palette-ref" exact-integer? i "an exact integer")
  (check-range "palette-ref"
               (lambda (i) (< -1 i (quotient (bytevector-length palette) 3)))
               i "a colour of the palette")
  (list (bytevector-u8-ref palette (* 3 i))
        (bytevector-u8-ref palette (+ 1 (* 3 i)))
        (bytevector-u8-ref palette (+ 2 (* 3 i)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Renderings

(define-record-type <rendering>
  (%make-rendering columns rows codepoints foreground background
                   width height source-width source-height)
  rendering?
  (columns rendering-columns)
  (rows rendering-rows)
  (codepoints rendering-codepoints)
  (foreground rendering-foreground)
  (background rendering-background)
  ;; The size in pixels of the image rendered, and of the image it was
  ;; made from before it was shrunk.
  (width rendering-width)
  (height rendering-height)
  (source-width rendering-source-width)
  (source-height rendering-source-height))

(define (rendering-cell->source r column row)
  "Return the pixel of the source image at the middle of the cell of
the rendering R at COLUMN, ROW, as a pair (X . Y): the image the
rendering was made from before it was shrunk, as image-renderings
records it."
  (check-type "rendering-cell->source" rendering? r "a rendering")
  (check-type "rendering-cell->source" exact-integer? column "an exact integer")
  (check-type "rendering-cell->source" exact-integer? row "an exact integer")
  (check-range "rendering-cell->source"
               (lambda (c) (< -1 c (rendering-columns r))) column
               "a column of the rendering")
  (check-range "rendering-cell->source"
               (lambda (c) (< -1 c (rendering-rows r))) row
               "a row of the rendering")
  (define (scale cell per source rendered)
    ;; The middle of the cell, in pixels of the rendering, to a pixel of
    ;; the source.
    (min (1- source)
         (max 0 (floor (/ (* (+ (* cell per) (/ per 2)) source) rendered)))))
  (cons (scale column 2 (rendering-source-width r) (rendering-width r))
        (scale row 3 (rendering-source-height r) (rendering-height r))))

(define (rendering-ref r column row)
  "Return the cell of the rendering R at COLUMN, ROW as a list of its
character, foreground index and background index."
  (check-type "rendering-ref" rendering? r "a rendering")
  (check-type "rendering-ref" exact-integer? column "an exact integer")
  (check-type "rendering-ref" exact-integer? row "an exact integer")
  (check-range "rendering-ref" (lambda (c) (< -1 c (rendering-columns r)))
               column "a column of the rendering")
  (check-range "rendering-ref" (lambda (c) (< -1 c (rendering-rows r)))
               row "a row of the rendering")
  (let ((i (+ column (* row (rendering-columns r)))))
    (list (integer->char (u32vector-ref (rendering-codepoints r) i))
          (u8vector-ref (rendering-foreground r) i)
          (u8vector-ref (rendering-background r) i))))

(define (default-colors palette)
  (if (eq? palette xterm-palette) xterm-portable-colors #f))

(define (check-colors who colors palette)
  (check-type who (lambda (cs) (or (not cs) (and (pair? cs) (list? cs))))
              colors "#f or a list of palette indices")
  (when colors
    (let ((n (if (bytevector? palette) (quotient (bytevector-length palette) 3) 256)))
      (for-each (lambda (c)
                  (check-type who exact-integer? c "an exact integer")
                  (check-range who (lambda (c) (< -1 c (min n 256))) c
                               "the index of a colour of the palette"))
                colors))))

(define* (image->rendering image #:key (palette xterm-palette)
                           (colors (default-colors palette)) dither?
                           source-size)
  "Render IMAGE, at its own size, in sextant characters with the colours
of PALETTE, a bytevector of 1 to 256 RGB triples: those whose indices
are in the list COLORS, or every one if it is #f.  By default, that is
xterm-portable-colors for xterm-palette, and every colour of another.
With DITHER?, what each cell's colours miss is spread over the cells
to its right and below, by Floyd-Steinberg dithering in linear light, so
that smooth shading is not drawn in bands, at the cost of some speckle.  A cell is 2 pixels
across and 3 down; at the right and bottom edges, the image's last
column and row are repeated to fill it.  SOURCE-SIZE, a list of a width
and a height, is the size of the image IMAGE was shrunk from, if it was,
for rendering-cell->source."
  (check-type "image->rendering" image? image "an image")
  (check-colors "image->rendering" colors palette)
  (check-type "image->rendering"
              (lambda (s) (or (not s)
                              (and (list? s) (= 2 (length s))
                                   (every exact-positive-integer? s))))
              source-size "#f or a list of two positive exact integers")
  (let ((source-size (or source-size (list (image-width image) (image-height image)))))
    (apply %make-rendering
           (append ((engine '%image->sextants) (image-pixels image)
                    (image-width image) (image-height image) palette
                    (and colors (u8-list->bytevector colors))
                    (and dither? #t))
                   (list (image-width image) (image-height image))
                   source-size))))

(define rendering-sizes
  ;; The names of the renderings image-renderings makes, and the most
  ;; pixels each has across and down.
  '((large 320 240)
    (medium 160 120)
    (small 80 60)))

(define* (image-renderings image #:key (palette xterm-palette)
                           (colors (default-colors palette)) dither?
                           (cell-aspect 1/2))
  "Return an alist of three renderings of IMAGE, large, medium and
small, as rendering-sizes gives them: each of IMAGE shrunk to fit that
size, and rendered with PALETTE, COLORS and DITHER?, as
image->rendering takes them.  CELL-ASPECT is the width over the height of a character cell;
the image is squashed as it is shrunk, so that it keeps its shape in
cells of that shape.  A cell's pixels are a
half of its width and a third of its height, so with 1/2 each is 3/4
as wide as tall."
  (check-type "image-renderings" image? image "an image")
  (check-type "image-renderings" real? cell-aspect "a real number")
  (check-range "image-renderings" positive? cell-aspect "positive")
  (let ((pixel-aspect (* 3/2 cell-aspect)))
    (map (lambda (size)
           (cons (car size)
                 (image->rendering (image-fit image (cadr size) (caddr size)
                                              #:pixel-aspect pixel-aspect)
                                   #:palette palette
                                   #:colors colors
                                   #:dither? dither?
                                   #:source-size (list (image-width image)
                                                       (image-height image)))))
         rendering-sizes)))
