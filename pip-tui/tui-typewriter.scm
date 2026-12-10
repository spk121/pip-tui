(define-module (pip-tui tui-typewriter)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui typecheck)
  #:use-module ((pip-tui tui-action) #:select (enqueue-symbolic-action))
  #:export (<tui-typewriter>
            tui-typewriter?
            tui-typewriter-new
            typewriter-hook
            typewriter-start-hook

            tui-typewriter-text
            tui-typewriter-set-text!
            tui-typewriter-add-text!
            tui-typewriter-rate
            tui-typewriter-set-rate!
            tui-typewriter-cursor
            tui-typewriter-set-cursor!
            tui-typewriter-advance!
            tui-typewriter-finish!
            tui-typewriter-done?

            ;; For subclasses, such as tui-terminal.
            tui-typewriter-lines
            tui-typewriter-first-line
            tui-typewriter-line-row
            tui-typewriter-row-line
            tui-typewriter-line-indent))

;;; tui-typewriter

;;; A tui-typewriter prints its text a character at a time, like the
;;; terminals of a certain wasteland.  The whole text is wrapped at
;;; word boundaries before any of it is shown, so a word never starts
;;; on one line and jumps to the next as it is typed.  When the text
;;; is longer than the widget, the lines scroll up as it types past
;;; the bottom.
;;;
;;; It types on idle events, RATE characters a second; the end of a
;;; line takes as long as a character.  It does not type while it is
;;; hidden, so text on a notebook page waits until the page is shown.
;;; When it has typed everything it queues the symbolic action
;;; (typewriter-done . WIDGET).
;;;
;;; Each time it types one or more graphic (non-space) characters, it
;;; runs typewriter-hook with the widget and a string of the characters
;;; typed since the last time.  (pip-tui audio)'s typeclick-attach!
;;; puts a tick on this hook.  When it starts typing, from the
;;; beginning of its text or after it had typed everything and was
;;; given more, it first runs typewriter-start-hook with the widget;
;;; drivegrind-attach! puts the sound of a disk drive on that.

;;; Properties, in addition to those of <tui-widget>:
;;; text      a string
;;; rate      characters a second
;;; cursor    #f, or a character to draw after the last one typed,
;;;           such as #\█, while there is more to type

(define typewriter-hook (make-hook 2))
(define typewriter-start-hook (make-hook 1))

(define-class <tui-typewriter> (<tui-widget>)
  (text #:init-keyword #:text #:init-value "")
  (rate #:init-keyword #:rate #:init-value 50)
  (cursor #:init-keyword #:cursor #:init-value #f)
  ;; The text, wrapped to the width: a vector of strings.
  (lines #:init-value #())
  ;; The width it was wrapped to, so that it is wrapped again only
  ;; when that changes.
  (wrap-width #:init-value #f)
  ;; Where typing has got to: the line, and the characters of it typed.
  (line #:init-value 0)
  (column #:init-value 0)
  ;; Graphic characters typed, to find the place again when the text is
  ;; wrapped again.
  (typed #:init-value 0)
  ;; The part of a character owed to the time since the last one.
  (owed #:init-value 0)
  (done #:init-value #f)
  ;; Whether typewriter-start-hook has run for what is being typed.
  (started #:init-value #f))

(define (tui-typewriter? x)
  (is-a? x <tui-typewriter>))

(define (check-text who text)
  (check-type who string? text "a string"))

(define (check-rate who rate)
  (check-type who real? rate "a real number")
  (check-range who non-negative-real? rate "0 or more"))

(define (check-cursor who cursor)
  (check-type who (lambda (c) (or (not c) (char? c))) cursor
              "#f or a character"))

(define (check-line who w i)
  (check-type who exact-integer? i "an exact integer"))

(define-method (initialize (w <tui-typewriter>) initargs)
  (let ([who (symbol->string (class-name (class-of w)))])
    (check-text who (get-keyword #:text initargs ""))
    (check-rate who (get-keyword #:rate initargs 50))
    (check-cursor who (get-keyword #:cursor initargs #f)))
  (next-method))

(define (tui-typewriter-new y x height width . properties)
  "Create a typewriter of HEIGHT lines and WIDTH columns with its
top-left corner at line Y, column X.  PROPERTIES are keywords and
values, such as #:text \"Welcome to ROBCO Industries\" #:rate 40."
  (apply make <tui-typewriter> #:y y #:x x #:height height #:width width
         properties))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Layout

(define (wrap text width)
  (if (<= width 0)
      #()
      (list->vector (string-render text 4 width 'none #f))))

(define (graphic? c)
  (not (char-whitespace? c)))

(define (graphic-count str)
  (string-count str graphic?))

(define (place-at-typed! w)
  ;; Set the line and column to just after the first TYPED graphic
  ;; characters of the lines.  Whitespace is not counted, as the spaces
  ;; where lines wrap differ from one width to another.
  (let ([lines (slot-ref w 'lines)])
    (let loop ([i 0] [left (slot-ref w 'typed)])
      (cond
       [(>= i (vector-length lines))
        (slot-set! w 'line (max 0 (1- i)))
        (slot-set! w 'column (if (zero? i) 0 (string-length (vector-ref lines (1- i)))))]
       [(zero? left)
        (slot-set! w 'line i)
        (slot-set! w 'column 0)]
       [(<= left (graphic-count (vector-ref lines i)))
        ;; It ends in this line: after its LEFTth graphic character.
        (let ([str (vector-ref lines i)])
          (let find ([k 0] [left left])
            (if (zero? left)
                (begin
                  (slot-set! w 'line i)
                  (slot-set! w 'column k))
                (find (1+ k) (if (graphic? (string-ref str k)) (1- left) left)))))]
       [else
        (loop (1+ i) (- left (graphic-count (vector-ref lines i))))]))))

(define (at-end? w)
  (let ([lines (slot-ref w 'lines)]
        [line (slot-ref w 'line)])
    (or (zero? (vector-length lines))
        (and (= line (1- (vector-length lines)))
             (= (slot-ref w 'column) (string-length (vector-ref lines line)))))))

(define (relayout! w)
  (slot-set! w 'lines (wrap (slot-ref w 'text) (slot-ref w 'wrap-width)))
  (place-at-typed! w)
  (slot-set! w 'done (at-end? w)))

(define-method (widget-prepare! (w <tui-typewriter>))
  (let ([width (coords-get-width (widget-content-coords w))])
    (unless (eqv? width (slot-ref w 'wrap-width))
      (slot-set! w 'wrap-width width)
      (relayout! w))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define (align-offset w str width)
  (case (widget-horizontal-alignment w)
    [(right) (max 0 (- width (string-width str)))]
    [(center) (max 0 (quotient (- width (string-width str)) 2))]
    [else 0]))

(define-method (tui-typewriter-first-line (w <tui-typewriter>) height)
  "Return the first line of the text to show in HEIGHT lines: by
default, the lines up to the one being typed, the last HEIGHT of them
once it is past the bottom.  A subclass can override this to scroll
the text in other ways."
  (max 0 (- (1+ (slot-ref w 'line)) height)))

(define (view w)
  ;; The lines shown and where: (FIRST LAST TOP), the first and last
  ;; lines of the text shown, and the row of the content area that
  ;; FIRST is drawn on.
  (let* ([coords (widget-content-coords w)]
         [height (coords-get-height coords)]
         [n (vector-length (slot-ref w 'lines))]
         [line (slot-ref w 'line)]
         [first (max 0 (min line (tui-typewriter-first-line w height)))]
         ;; Vertical alignment places the whole text, as it will be.
         [top (if (>= n height)
                  0
                  (case (widget-vertical-alignment w)
                    [(bottom) (- height n)]
                    [(center) (quotient (- height n) 2)]
                    [else 0]))])
    (list first (min line (+ first (- height top) -1)) top)))

(define (tui-typewriter-lines w)
  "Return the text of the typewriter W as it is wrapped: a vector of
strings, one for each line, typed or not."
  (slot-ref w 'lines))

(define (tui-typewriter-line-row w i)
  "Return the row of the content area of the typewriter W that line I
of its wrapped text is drawn on, or #f if it is not shown."
  (check-line "tui-typewriter-line-row" w i)
  (let ([v (view w)])
    (and (<= (car v) i (cadr v))
         (+ (caddr v) (- i (car v))))))

(define (tui-typewriter-row-line w row)
  "Return the line of the wrapped text of the typewriter W drawn on
ROW of its content area, or #f if none is."
  (check-type "tui-typewriter-row-line" exact-integer? row "an exact integer")
  (let* ([v (view w)]
         [i (+ (car v) (- row (caddr v)))])
    (and (<= (car v) i (cadr v)) i)))

(define (tui-typewriter-line-indent w i)
  "Return the cells before line I of the wrapped text of the typewriter
W, from its horizontal alignment."
  (check-line "tui-typewriter-line-indent" w i)
  (check-range "tui-typewriter-line-indent"
               (lambda (i) (< -1 i (vector-length (slot-ref w 'lines)))) i
               "a line of the wrapped text")
  (align-offset w (vector-ref (slot-ref w 'lines) i)
                (coords-get-width (widget-content-coords w))))

(define-method (widget-draw (w <tui-typewriter>) coords)
  (let* ([pan (widget-panel w)]
         [height (coords-get-height coords)]
         [width (coords-get-width coords)]
         [lines (slot-ref w 'lines)]
         [line (slot-ref w 'line)]
         [column (slot-ref w 'column)]
         [y0 (coords-get-start-y coords)]
         [x0 (coords-get-start-x coords)])
    (unless (or (zero? (vector-length lines)) (<= height 0) (<= width 0))
      (attr-set! pan (widget-attributes w)
                 (color-indices-get-color-pair-index (widget-text-color w)
                                                     (widget-bg-color w)))
      (let* ([v (view w)]
             [first (car v)]
             [top (caddr v)])
        (do ([i first (1+ i)]) ((> i (cadr v)))
          (let* ([full (vector-ref lines i)]
                 [shown (if (= i line) (substring full 0 column) full)]
                 [x (+ x0 (align-offset w full width))]
                 [y (+ y0 top (- i first))])
            (addstr pan (string-trim-right-to-width shown (- width (- x x0)))
                    #:y y #:x x)
            (when (and (= i line) (slot-ref w 'cursor) (not (slot-ref w 'done)))
              (let ([cx (+ x (string-width shown))])
                (when (< cx (+ x0 width))
                  (addstr pan (string (slot-ref w 'cursor)) #:y y #:x cx))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Typing

(define (type-one! w)
  ;; Type the next character, or the end of a line.  Return the
  ;; character, #\newline for a line end, or #f at the end.
  (let* ([lines (slot-ref w 'lines)]
         [line (slot-ref w 'line)]
         [column (slot-ref w 'column)])
    (cond
     [(at-end? w) #f]
     [(< column (string-length (vector-ref lines line)))
      (let ([c (string-ref (vector-ref lines line) column)])
        (slot-set! w 'column (1+ column))
        (when (graphic? c)
          (slot-set! w 'typed (1+ (slot-ref w 'typed))))
        c)]
     [else
      (slot-set! w 'line (1+ line))
      (slot-set! w 'column 0)
      #\newline])))

(define (finish-typing! w typed silent)
  ;; After typing the characters TYPED, a list in reverse: run the
  ;; hooks, unless SILENT, draw, and tell if it is all typed.
  (unless (or (null? typed) (slot-ref w 'started))
    (slot-set! w 'started #t)
    (unless silent
      (run-hook typewriter-start-hook w)))
  (let ([graphic (filter graphic? (reverse typed))])
    (unless (or silent (null? graphic))
      (run-hook typewriter-hook w (list->string graphic))))
  (unless (null? typed)
    (when (at-end? w)
      (slot-set! w 'done #t)
      (slot-set! w 'owed 0)
      (enqueue-symbolic-action 'typewriter-done w))
    (widget-render! w)))

(define* (tui-typewriter-advance! w n #:key silent)
  "Type the next N characters of the typewriter W, counting each line
end as one, as if N characters' worth of time had passed.  With
SILENT, the hooks do not run, as for catching up with typing that
happened unseen."
  (check-type "tui-typewriter-advance!" exact-non-negative-integer? n
              "an exact non-negative integer")
  (unless (slot-ref w 'done)
    (let loop ([n n] [typed '()])
      (let ([c (and (positive? n) (type-one! w))])
        (if c
            (loop (1- n) (cons c typed))
            (finish-typing! w typed silent))))))

(define (tui-typewriter-finish! w)
  "Show all the text of the typewriter W at once, as when the user
presses a key to skip the typing."
  (unless (slot-ref w 'done)
    (let* ([lines (slot-ref w 'lines)]
           [n (vector-length lines)])
      (slot-set! w 'typed (apply + (map graphic-count (vector->list lines))))
      (place-at-typed! w)
      (slot-set! w 'done #t)
      (slot-set! w 'started #t)
      (slot-set! w 'owed 0)
      (enqueue-symbolic-action 'typewriter-done w)
      (widget-render! w))))

(define (tui-typewriter-done? w)
  "Return #t if the typewriter W has typed all of its text."
  (slot-ref w 'done))

(define-method (widget-handle-event (w <tui-typewriter>) event)
  (when (and (idle-event? event)
             (not (slot-ref w 'done))
             (not (widget-hidden? w)))
    (let* ([owed (+ (slot-ref w 'owed)
                    (* (cdr (event-get-data event)) (slot-ref w 'rate)))]
           [n (inexact->exact (floor owed))])
      (slot-set! w 'owed (- owed n))
      (when (positive? n)
        (tui-typewriter-advance! w n))))
  (next-method))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Properties

(define (tui-typewriter-text w)
  (slot-ref w 'text))

(define (tui-typewriter-set-text! w text)
  "Replace the text of the typewriter W with TEXT, and start typing it
from the beginning."
  (check-text "tui-typewriter-set-text!" text)
  (slot-set! w 'text text)
  (slot-set! w 'typed 0)
  (slot-set! w 'owed 0)
  (slot-set! w 'started #f)
  (relayout! w)
  (widget-render! w))

(define (tui-typewriter-add-text! w text)
  "Add TEXT to the end of the text of the typewriter W, to be typed
after what is there, as a terminal prints more output."
  (check-text "tui-typewriter-add-text!" text)
  (slot-set! w 'text (string-append (slot-ref w 'text) text))
  (when (slot-ref w 'done)
    (slot-set! w 'owed 0)
    (slot-set! w 'started #f))
  (relayout! w)
  (widget-render! w))

(define (tui-typewriter-rate w)
  (slot-ref w 'rate))

(define (tui-typewriter-set-rate! w rate)
  "Set the speed of the typewriter W to RATE characters a second."
  (check-rate "tui-typewriter-set-rate!" rate)
  (slot-set! w 'rate rate))

(define-widget-property cursor tui-typewriter-cursor tui-typewriter-set-cursor!
  check-cursor)
