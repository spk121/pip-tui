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
;;; by default the 256 colours of xterm.  For each cell, it chooses the
;;; pair of colours, and which pixels show which, with the least error:
;;; the sum over the six pixels of the square of the CIE76 distance
;;; between the pixel and the colour that shows it.
;;;
;;; A rendering has a size in cells, (rendering-columns R) by
;;; (rendering-rows R), and three vectors, each with a value for every
;;; cell, across and then down: (rendering-codepoints R), a u32vector
;;; of Unicode code points, and (rendering-foreground R) and
;;; (rendering-background R), u8vectors of palette indices.  The
;;; foreground shows at most three of a cell's six pixels.  As well as
;;; the sextants, it uses U+258C for a cell whose left column is one
;;; colour and right column another, and a space for a cell of one
;;; colour, whose foreground and background are both that colour.
;;;
;;; (image-renderings IMAGE) makes three, of the image shrunk to fit
;;; 320 x 240, 160 x 120 and 80 x 60 pixels; in cells, 160 x 80, 80 x 40
;;; and 40 x 20 at most:
;;;
;;;   (define r (image-renderings (load-png "gaucho.png")))
;;;   (rendering-columns (assq-ref r 'small))
;;;
;;; An image is never enlarged: one smaller than a size is rendered at
;;; its own size.

(define-module (pip-tui image)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-4)
  #:use-module (srfi srfi-9)
  #:use-module (rnrs bytevectors)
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
            palette-ref

            rendering?
            rendering-columns
            rendering-rows
            rendering-codepoints
            rendering-foreground
            rendering-background
            rendering-ref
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
  (if (and (= width (image-width image)) (= height (image-height image)))
      image
      (%make-image width height
                   ((engine '%image-resize) (image-pixels image)
                    (image-width image) (image-height image)
                    width height))))

(define (image-fit image max-width max-height)
  "Return IMAGE shrunk, keeping its aspect ratio, to be no wider than
MAX-WIDTH and no taller than MAX-HEIGHT, or IMAGE itself if it fits."
  (let* ((w (image-width image))
         (h (image-height image))
         (scale (min 1 (/ max-width w) (/ max-height h))))
    (image-resize image
                  (max 1 (min max-width (round (* w scale))))
                  (max 1 (min max-height (round (* h scale)))))))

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

(define (palette-ref palette i)
  "Return colour I of PALETTE, a bytevector of RGB triples, as a list
of red, green and blue."
  (list (bytevector-u8-ref palette (* 3 i))
        (bytevector-u8-ref palette (+ 1 (* 3 i)))
        (bytevector-u8-ref palette (+ 2 (* 3 i)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Renderings

(define-record-type <rendering>
  (%make-rendering columns rows codepoints foreground background)
  rendering?
  (columns rendering-columns)
  (rows rendering-rows)
  (codepoints rendering-codepoints)
  (foreground rendering-foreground)
  (background rendering-background))

(define (rendering-ref r column row)
  "Return the cell of the rendering R at COLUMN, ROW as a list of its
character, foreground index and background index."
  (let ((i (+ column (* row (rendering-columns r)))))
    (list (integer->char (u32vector-ref (rendering-codepoints r) i))
          (u8vector-ref (rendering-foreground r) i)
          (u8vector-ref (rendering-background r) i))))

(define* (image->rendering image #:key (palette xterm-palette))
  "Render IMAGE, at its own size, in sextant characters with the colours
of PALETTE, a bytevector of 1 to 256 RGB triples.  A cell is 2 pixels
across and 3 down; at the right and bottom edges, the image's last
column and row are repeated to fill it."
  (apply %make-rendering
         ((engine '%image->sextants) (image-pixels image)
          (image-width image) (image-height image) palette)))

(define rendering-sizes
  ;; The names of the renderings image-renderings makes, and the most
  ;; pixels each has across and down.
  '((large 320 240)
    (medium 160 120)
    (small 80 60)))

(define* (image-renderings image #:key (palette xterm-palette))
  "Return an alist of three renderings of IMAGE, large, medium and
small, as rendering-sizes gives them: each of IMAGE shrunk to fit that
size, and rendered with PALETTE."
  (map (lambda (size)
         (cons (car size)
               (image->rendering (image-fit image (cadr size) (caddr size))
                                 #:palette palette)))
       rendering-sizes))
