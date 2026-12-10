;;; (pip-tui tui-entry) -- a one-line text entry

;;; A tui-entry is a single line of editable text, such as the prompt
;;; of a terminal.  It shows an optional prompt, such as "> ", then the
;;; text.  Text wider than the entry scrolls sideways to keep the
;;; cursor in view.
;;;
;;;   printable keys        insert at the cursor
;;;   Backspace, Delete     delete before or at the cursor
;;;   Left, Right           move the cursor
;;;   Home, Ctrl-A          move to the start
;;;   End, Ctrl-E           move to the end
;;;   Ctrl-U                delete everything before the cursor
;;;   Ctrl-K                delete everything from the cursor on
;;;   Enter                 submit the text
;;;   mouse click           ask for the focus and move the cursor there
;;;
;;; While the entry has the keyboard focus, the cursor is drawn as a
;;; cell in reverse.  Keys it does not use, such as Tab, Up and Down,
;;; go on to other widgets.
;;;
;;; The entry sends these symbolic actions:
;;;   (entry-change TEXT ENTRY)   the text was edited
;;;   (entry-submit TEXT ENTRY)   Enter was pressed
;;;
;;; Register the entry with action-map-add-focusable! so that it gets
;;; keys while it has the focus.

;;; Properties, in addition to those of <tui-widget>:
;;; text        the text, a string
;;; prompt      a string drawn before the text
;;; max-length  the most characters the text may have, or #f

(define-module (pip-tui tui-entry)
  #:use-module (srfi srfi-1)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui typecheck)
  #:export (<tui-entry>
            tui-entry?
            tui-entry-new
            tui-entry-text
            tui-entry-set-text!
            tui-entry-cursor
            tui-entry-set-cursor!
            tui-entry-prompt
            tui-entry-set-prompt!
            tui-entry-max-length
            tui-entry-set-max-length!

            insertable-char?
            backspace-key?
            index-at-column))

(define-class <tui-entry> (<tui-widget>)
  (text #:init-keyword #:text #:init-value "")
  (prompt #:init-keyword #:prompt #:init-value "")
  (max-length #:init-keyword #:max-length #:init-value #f)
  ;; The index of the character the cursor is on, and of the first
  ;; character shown.
  (cursor #:init-value 0)
  (scroll #:init-value 0))

(define (tui-entry? x)
  (is-a? x <tui-entry>))

(define (check-prompt who prompt)
  (check-type who string? prompt "a string"))

(define (check-max-length who max)
  (check-type who (lambda (m) (or (not m) (exact-non-negative-integer? m))) max
              "#f or an exact non-negative integer"))

(define-method (initialize (E <tui-entry>) initargs)
  (check-prompt "tui-entry-new" (get-keyword #:prompt initargs ""))
  (check-max-length "tui-entry-new" (get-keyword #:max-length initargs #f))
  (check-type "tui-entry-new" string? (get-keyword #:text initargs "") "a string")
  (next-method)
  (tui-entry-set-text! E (slot-ref E 'text)))

(define (tui-entry-new y x height width . properties)
  "Create a text entry of HEIGHT lines and WIDTH columns with its
top-left corner at line Y, column X.  PROPERTIES are keywords and
values, such as #:prompt \"> \" #:text \"\" #:max-length 20."
  (apply make <tui-entry> #:y y #:x x #:height height #:width width
         properties))

(define-widget-property prompt tui-entry-prompt tui-entry-set-prompt!
  check-prompt)

(define (tui-entry-max-length E)
  (slot-ref E 'max-length))

(define (tui-entry-set-max-length! E max)
  (check-max-length "tui-entry-set-max-length!" max)
  (slot-set! E 'max-length max)
  (let* ([text (slot-ref E 'text)]
         [len (if max (min max (string-length text)) (string-length text))])
    (slot-set! E 'text (substring text 0 len))
    (slot-set! E 'cursor (min (slot-ref E 'cursor) len))
    (slot-set! E 'scroll (min (slot-ref E 'scroll) len)))
  (widget-prepare! E)
  (widget-render! E))

(define (tui-entry-text E)
  (slot-ref E 'text))

(define (tui-entry-set-text! E text)
  "Set the text of the entry E to TEXT, with the cursor at its end.
This does not send entry-change."
  (check-type "tui-entry-set-text!" string? text "a string")
  (let ([max (slot-ref E 'max-length)])
    (slot-set! E 'text (if (and max (> (string-length text) max))
                           (string-take text max)
                           text)))
  (slot-set! E 'cursor (string-length (slot-ref E 'text)))
  (widget-render! E))

(define (tui-entry-cursor E)
  "The index of the character the cursor of the entry E is on; the
length of the text if it is at the end."
  (slot-ref E 'cursor))

(define (tui-entry-set-cursor! E i)
  (check-type "tui-entry-set-cursor!" exact-integer? i "an exact integer")
  (slot-set! E 'cursor (max 0 (min i (string-length (slot-ref E 'text)))))
  (widget-render! E))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers, shared with the multi-line text area

(define (insertable-char? c)
  "True if the key C is a character to insert as text."
  (and (char? c)
       (or (char=? c #\space)
           (char-set-contains? char-set:graphic c))))

(define (backspace-key? c)
  (or (eqv? c KEY_BACKSPACE) (eqv? c #\backspace) (eqv? c #\delete)))

(define (index-at-column str start col)
  "The index of the character of STR, counting from START, that covers
column COL, where START is at column 0; or the length of STR if COL is
past its end."
  (let loop ([i start] [x 0])
    (cond
     [(>= i (string-length str)) i]
     [else
      (let ([w (string-width (string (string-ref str i)))])
        (if (< col (+ x w))
            i
            (loop (1+ i) (+ x w))))])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define (text-width-between str start end)
  (string-width (substring str start end)))

(define (scroll-to-cursor! E avail)
  "Scroll so that the cursor is in the AVAIL columns for the text,
with room for the cursor cell itself."
  (let* ([text (slot-ref E 'text)]
         [cursor (slot-ref E 'cursor)]
         [cursor-w (if (< cursor (string-length text))
                       (string-width (string (string-ref text cursor)))
                       1)])
    (when (< cursor (slot-ref E 'scroll))
      (slot-set! E 'scroll cursor))
    (let loop ()
      (when (and (< (slot-ref E 'scroll) cursor)
                 (> (+ (text-width-between text (slot-ref E 'scroll) cursor) cursor-w)
                    avail))
        (slot-set! E 'scroll (1+ (slot-ref E 'scroll)))
        (loop)))))

(define (visible-text text start avail)
  "The characters of TEXT from START that fit in AVAIL columns."
  (let loop ([i start] [w 0])
    (if (>= i (string-length text))
        (substring text start i)
        (let ([cw (string-width (string (string-ref text i)))])
          (if (> (+ w cw) avail)
              (substring text start i)
              (loop (1+ i) (+ w cw)))))))

(define-method (widget-draw (E <tui-entry>) coords)
  (unless (coords-zero-area? coords)
    (let* ([pan (widget-panel E)]
           [attr (widget-attributes E)]
           [fg (widget-text-color E)]
           [bg (widget-bg-color E)]
           [y (coords-get-start-y coords)]
           [x0 (coords-get-start-x coords)]
           [w (coords-get-width coords)]
           [prompt (slot-ref E 'prompt)]
           [prompt (if (> (string-width prompt) w)
                       (string-trim-right-to-width prompt w)
                       prompt)]
           [pw (string-width prompt)]
           [avail (- w pw)]
           [text (slot-ref E 'text)])
      (attr-set! pan attr (color-indices-get-color-pair-index fg bg))
      (addstr pan prompt #:y y #:x x0)
      (when (positive? avail)
        (scroll-to-cursor! E avail)
        (let* ([start (slot-ref E 'scroll)]
               [shown (visible-text text start avail)]
               [cursor (slot-ref E 'cursor)])
          (addstr pan shown #:y y #:x (+ x0 pw))
          (when (widget-focused? E)
            (attr-set! pan attr (color-indices-get-color-pair-index bg fg))
            (addstr pan (if (< cursor (string-length text))
                            (string (string-ref text cursor))
                            " ")
                    #:y y
                    #:x (+ x0 pw (text-width-between text start cursor)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events

(define (edit! E text cursor)
  (slot-set! E 'text text)
  (slot-set! E 'cursor cursor)
  (widget-render! E)
  (enqueue-symbolic-action 'entry-change (list text E)))

(define (handle-key E c)
  (let* ([text (slot-ref E 'text)]
         [cursor (slot-ref E 'cursor)]
         [len (string-length text)]
         [max (slot-ref E 'max-length)])
    (define (move! i)
      (tui-entry-set-cursor! E i)
      #t)
    (cond
     [(or (eqv? c KEY_ENTER) (eqv? c #\newline) (eqv? c #\return))
      (enqueue-symbolic-action 'entry-submit (list text E))
      #t]
     [(insertable-char? c)
      (unless (and max (>= len max))
        (edit! E (string-append (substring text 0 cursor) (string c)
                                (substring text cursor))
               (1+ cursor)))
      #t]
     [(backspace-key? c)
      (when (positive? cursor)
        (edit! E (string-append (substring text 0 (1- cursor)) (substring text cursor))
               (1- cursor)))
      #t]
     [(eqv? c KEY_DC)
      (when (< cursor len)
        (edit! E (string-append (substring text 0 cursor) (substring text (1+ cursor)))
               cursor))
      #t]
     [(eqv? c #\nak)                    ; Ctrl-U
      (when (positive? cursor)
        (edit! E (substring text cursor) 0))
      #t]
     [(eqv? c #\vt)                     ; Ctrl-K
      (when (< cursor len)
        (edit! E (substring text 0 cursor) cursor))
      #t]
     [(eqv? c KEY_LEFT) (move! (1- cursor))]
     [(eqv? c KEY_RIGHT) (move! (1+ cursor))]
     [(or (eqv? c KEY_HOME) (eqv? c #\soh)) (move! 0)]      ; Ctrl-A
     [(or (eqv? c KEY_END) (eqv? c #\enq)) (move! len)]     ; Ctrl-E
     [else #f])))

(define (handle-mouse E m)
  (let ([pos (mouse-trafo (widget-panel E) (third m) (second m) #f)])
    (cond
     [(and pos (logtest (fifth m) (logior BUTTON1_CLICKED BUTTON1_PRESSED)))
      (enqueue-symbolic-action 'focus-request E)
      (let* ([coords (widget-content-coords E)]
             [col (- (cadr pos) (coords-get-start-x coords)
                     (string-width (slot-ref E 'prompt)))])
        (when (and (= (car pos) (coords-get-start-y coords)) (>= col 0))
          (tui-entry-set-cursor!
           E (index-at-column (slot-ref E 'text) (slot-ref E 'scroll) col))))
      #t]
     [else #f])))

(define-method (widget-handle-event (E <tui-entry>) event)
  (cond
   [(kbd-event? event) (handle-key E (event-get-data event))]
   [(mouse-event? event) (handle-mouse E (event-get-data event))]
   [else (next-method)]))
