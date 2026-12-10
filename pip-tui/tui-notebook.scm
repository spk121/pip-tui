;;; (pip-tui tui-notebook) -- pages of widgets chosen with tabs

;;; A tui-notebook keeps several pages, each a list of widgets, and
;;; shows one page at a time.  Its tab bar is a horizontal line with
;;; the page labels on it, like the bottom or top edge of a box around
;;; the page:
;;;
;;;   └─── Local Map ─── World Map ─── Quests ─── Notes ─── Radio ───┘
;;;
;;; With #:boxed? #t, the default, the current tab is drawn in a box.
;;; At the bottom of the screen, the box straddles the line:
;;;
;;;      ┌───────────┐
;;;   └──┤ Local Map ├─── World Map ─── Quests ─── Notes ─── Radio ───┘
;;;      └───────────┘
;;;
;;; and at the top, with #:tab-position 'top, the labels sit on the
;;; line and the box opens onto the page below:
;;;
;;;      ┌───────────┐
;;;      │ Local Map │    World Map     Quests     Notes     Radio
;;;   ┌──┴───────────┴────────────────────────────────────────────┐
;;;
;;; A boxed tab bar is 3 lines tall; without the box it is the 1 line
;;; of the line and labels, and the current label is drawn in bold in
;;; current-color.  The tab bar is drawn at the bottom of the widget
;;; for 'bottom, and at the top for 'top.
;;;
;;;   1 to 9            show the first to ninth page
;;;   Left, Right       show the previous or next page
;;;   mouse click       show the page whose label was clicked
;;;
;;; The notebook usually does not have the focus, so it gets only the
;;; keys that the focused widget does not use.  A list menu uses Left
;;; and Right to scroll, but no widget uses the number keys.
;;;
;;; A label is drawn in reverse while the mouse pointer is over it, to
;;; show that it can be clicked.  The pointer is seen only if the
;;; program asks for mouse movement, with
;;; (mousemask (logior ALL_MOUSE_EVENTS REPORT_MOUSE_POSITION)), and the
;;; terminal reports it.
;;;
;;; The notebook does not place the widgets of its pages: give them
;;; positions or #:layout procedures that keep them clear of the tab
;;; bar.  It shows the widgets of the current page and hides the rest.
;;; Hidden widgets get no key or mouse events.
;;;
;;; tui-notebook-attach! registers the notebook with an action map and
;;; manages the keyboard focus of the pages: only the focusable widgets
;;; of the current page take part in focus, and each page remembers
;;; which of its widgets had the focus.  Register the widgets of every
;;; page with the action map, and the focusable ones with
;;; action-map-add-focusable!, before attaching the notebook.
;;;
;;; When the page changes, the notebook sends the symbolic action
;;;   (notebook-change INDEX LABEL NOTEBOOK)
;;; and runs notebook-change-hook with INDEX, LABEL and NOTEBOOK at
;;; once.  (pip-tui audio)'s tabclick-attach! makes a sound on it.

;;; Properties, in addition to those of <tui-widget>:
;;; tab-position   'bottom or 'top
;;; boxed?         #t to draw the current tab in a box
;;; current-color  the colour of the current label when not boxed
;;; line-color     the colour of the line and the box; by default,
;;;                border-color

(define-module (pip-tui tui-notebook)
  #:use-module (srfi srfi-1)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui action-map)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui pip-color-names)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui tui-button)
  #:use-module (pip-tui typecheck)
  #:export (<tui-notebook>
            tui-notebook?
            tui-notebook-new
            notebook-change-hook
            tui-notebook-attach!
            tui-notebook-current
            tui-notebook-set-current!
            tui-notebook-length
            tui-notebook-labels
            tui-notebook-page-widgets
            tui-notebook-add-page!
            tui-notebook-hover
            tui-notebook-tab-position
            tui-notebook-set-tab-position!
            tui-notebook-boxed?
            tui-notebook-set-boxed!
            tui-notebook-current-color
            tui-notebook-set-current-color!
            tui-notebook-line-color
            tui-notebook-set-line-color!
            tui-notebook-bar-height))

;; Run with the index, label and notebook of each page change.
(define notebook-change-hook (make-hook 3))

;; A page is a label and a list of widgets.  While a notebook is
;; attached to an action map, a page that is not shown also keeps the
;; focusable widgets that were taken out of focus, and the one that had
;; the focus.
(define-class <page> ()
  (label #:init-keyword #:label)
  (widgets #:init-keyword #:widgets #:init-value '())
  (focusables #:init-value '())
  (focus #:init-value #f))

(define-class <tui-notebook> (<tui-widget>)
  (pages #:init-value '())
  (current #:init-value 0)
  (hover #:init-value #f)
  (tab-position #:init-keyword #:tab-position #:init-value 'bottom)
  (boxed #:init-keyword #:boxed? #:init-value #t)
  (current-color #:init-keyword #:current-color
                 #:init-value COLOR_INDEX_PIPLIGHTGREEN1)
  (line-color #:init-keyword #:line-color #:init-value #f)
  (action-map #:init-value #f))

(define (tui-notebook? x)
  (is-a? x <tui-notebook>))

(define (widget-list? x)
  (and (list? x) (every tui-widget? x)))

(define (page-spec? x)
  (or (string? x)
      (and (pair? x) (string? (car x)) (widget-list? (cdr x)))))

(define (check-tab-position who x)
  (check-type who (lambda (p) (memq p '(top bottom))) x "top or bottom"))

(define (check-color who x)
  (check-type who (lambda (c) (and (exact-integer? c) (<= 0 c 255))) x
              "a colour index from 0 to 255"))

(define (check-page who nb i)
  (check-type who exact-integer? i "an exact integer")
  (check-range who (lambda (i) (< -1 i (tui-notebook-length nb))) i
               "the index of a page"))

(define (->page spec)
  (if (string? spec)
      (make <page> #:label spec)
      (make <page> #:label (car spec) #:widgets (cdr spec))))

(define (tui-notebook-new y x height width pages . properties)
  "Create a notebook whose tab bar is HEIGHT lines and WIDTH columns,
with its top-left corner at line Y, column X.  PAGES is a list with an
element for each page: a list of its label and its widgets, or just a
label.  The first page is shown.  PROPERTIES are keywords and values,
such as #:tab-position 'top or #:boxed? #f.  tui-notebook-bar-height
gives the height the tab bar needs."
  (check-type "tui-notebook-new" (lambda (p) (and (list? p) (every page-spec? p)))
              pages "a list of labels, or of lists of a label and widgets")
  (check-tab-position "tui-notebook-new" (get-keyword #:tab-position properties 'bottom))
  (check-color "tui-notebook-new"
               (get-keyword #:current-color properties COLOR_INDEX_PIPLIGHTGREEN1))
  (let ([line-color (get-keyword #:line-color properties #f)])
    (when line-color (check-color "tui-notebook-new" line-color)))
  (let ([nb (apply make <tui-notebook> #:y y #:x x #:height height #:width width
                   properties)])
    (slot-set! nb 'pages (map ->page pages))
    (show-current-page! nb)
    (widget-render! nb)
    nb))

(define (tui-notebook-bar-height boxed)
  "The number of lines a tab bar needs: 3 if BOXED, or 1."
  (if boxed 3 1))

(define-widget-property tab-position
  tui-notebook-tab-position tui-notebook-set-tab-position!
  check-tab-position)
(define-widget-property boxed tui-notebook-boxed? tui-notebook-set-boxed!)
(define-widget-property current-color
  tui-notebook-current-color tui-notebook-set-current-color!
  check-color)
(define-widget-property line-color
  tui-notebook-line-color tui-notebook-set-line-color!
  (lambda (who c) (when c (check-color who c))))

(define (pages nb) (slot-ref nb 'pages))

(define (tui-notebook-length nb)
  "The number of pages of the notebook NB."
  (length (pages nb)))

(define (tui-notebook-labels nb)
  "The labels of the pages of the notebook NB."
  (map (lambda (p) (slot-ref p 'label)) (pages nb)))

(define (tui-notebook-page-widgets nb i)
  "The widgets of page I of the notebook NB."
  (check-page "tui-notebook-page-widgets" nb i)
  (slot-ref (list-ref (pages nb) i) 'widgets))

(define (tui-notebook-current nb)
  "The index of the page the notebook NB shows, counting from 0, or #f
if it has no pages."
  (and (pair? (pages nb)) (slot-ref nb 'current)))

(define (tui-notebook-hover nb)
  "The index of the tab the mouse pointer is over, or #f."
  (slot-ref nb 'hover))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Pages and focus

(define (show-current-page! nb)
  "Show the widgets of the current page and hide the rest.  A widget
on several pages is shown if it is on the current one."
  (let ([shown (if (tui-notebook-current nb)
                   (tui-notebook-page-widgets nb (slot-ref nb 'current))
                   '())])
    (for-each (lambda (p)
                (for-each (lambda (w)
                            (unless (memq w shown) (widget-hide! w)))
                          (slot-ref p 'widgets)))
              (pages nb))
    (for-each widget-show! shown)))

(define (remember-focus! nb page)
  "Remember which widgets of PAGE are focusable, and which of them has
the focus."
  (let* ([amap (slot-ref nb 'action-map)]
         [focus (action-map-get-focus amap)]
         [ws (filter (lambda (w) (action-map-focusable? amap w))
                     (slot-ref page 'widgets))])
    (slot-set! page 'focusables ws)
    (slot-set! page 'focus (and (memq focus ws) focus))))

(define (put-away-focus! nb page)
  "Take the focusable widgets of PAGE out of focus, except those also
on the current page."
  (let ([amap (slot-ref nb 'action-map)]
        [shown (tui-notebook-page-widgets nb (slot-ref nb 'current))])
    (for-each (lambda (w)
                (unless (memq w shown)
                  (action-map-remove-focusable! amap w)))
              (slot-ref page 'focusables))))

(define (bring-back-focus! nb page)
  "Make the focusable widgets of PAGE take part in focus again, and
give the focus to the one that had it, or else keep it on a widget of
PAGE, or else give it to the first."
  (let* ([amap (slot-ref nb 'action-map)]
         [ws (slot-ref page 'focusables)]
         [focus (action-map-get-focus amap)])
    (for-each (lambda (w) (action-map-add-focusable! amap w)) ws)
    (let ([target (or (slot-ref page 'focus)
                      (and (memq focus ws) focus)
                      (and (pair? ws) (car ws)))])
      (when target
        (action-map-set-focus! amap target)))))

(define (tui-notebook-attach! nb amap)
  "Register the notebook NB with the action map AMAP, and manage the
keyboard focus of its pages: the focusable widgets of pages that are
not shown stop taking part in focus until their page is shown.  A
widget on the page shown stays focusable, even if it is also on other
pages."
  (check-type "tui-notebook-attach!" action-map? amap "an action map")
  (slot-set! nb 'action-map amap)
  ;; The notebook goes first, so that it sees the pointer leave its
  ;; tabs even when another widget uses the mouse event.
  (action-map-add-action-first! amap (widget-action-handler) nb)
  ;; Note what is focusable before taking anything out of focus.
  (for-each (lambda (p) (remember-focus! nb p)) (pages nb))
  (let ([current (tui-notebook-current nb)])
    (for-each (lambda (p i)
                (unless (eqv? i current)
                  (put-away-focus! nb p)))
              (pages nb) (iota (length (pages nb))))))

(define (tui-notebook-set-current! nb i)
  "Show page I of the notebook NB, and send (notebook-change I LABEL
NB) if the page changed."
  (check-page "tui-notebook-set-current!" nb i)
  (let ([old (slot-ref nb 'current)])
    (unless (= i old)
      (when (slot-ref nb 'action-map)
        (remember-focus! nb (list-ref (pages nb) old)))
      (slot-set! nb 'current i)
      (show-current-page! nb)
      (when (slot-ref nb 'action-map)
        (put-away-focus! nb (list-ref (pages nb) old))
        (bring-back-focus! nb (list-ref (pages nb) i)))
      (widget-render! nb)
      (let ([label (slot-ref (list-ref (pages nb) i) 'label)])
        (run-hook notebook-change-hook i label nb)
        (enqueue-symbolic-action 'notebook-change (list i label nb))))))

(define (tui-notebook-add-page! nb label widgets)
  "Add a page with LABEL and WIDGETS after the last page of the
notebook NB.  Its widgets are hidden unless it is the only page."
  (check-type "tui-notebook-add-page!" string? label "a string")
  (check-type "tui-notebook-add-page!" widget-list? widgets "a list of widgets")
  (slot-set! nb 'pages (append (pages nb)
                               (list (make <page> #:label label #:widgets widgets))))
  (show-current-page! nb)
  (when (and (slot-ref nb 'action-map) (> (tui-notebook-length nb) 1))
    (remember-focus! nb (last (pages nb)))
    (put-away-focus! nb (last (pages nb))))
  (widget-render! nb))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Geometry

;; Each label is drawn with a space either side, after three cells of
;; line:  ─── Label ─── Label ───.  A box around the current label
;; takes the place of the line cells next to its spaces.

(define (tab-starts nb)
  "The column of the first character of each label, counting from the
start of the line."
  (let loop ([labels (tui-notebook-labels nb)] [col 1] [acc '()])
    (if (null? labels)
        (reverse acc)
        (let ([start (+ col 4)])
          (loop (cdr labels) (+ start (string-width (car labels)) 1)
                (cons start acc))))))

(define (bar-rows nb coords)
  "The lines of the tab bar, relative to the panel, as a list (BOX-TOP
LABELS LINE BOX-BOTTOM), any of which may be #f."
  (let* ([y0 (coords-get-start-y coords)]
         [h (coords-get-height coords)]
         [boxed (slot-ref nb 'boxed)]
         [top (if (eq? (slot-ref nb 'tab-position) 'top)
                  y0
                  (+ y0 (max 0 (- h (tui-notebook-bar-height boxed)))))])
    (cond
     [(not boxed) (list #f top top #f)]
     [(eq? (slot-ref nb 'tab-position) 'top)
      (list top (+ top 1) (+ top 2) #f)]
     [else (list top (+ top 1) (+ top 1) (+ top 2))])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define-method (widget-draw (nb <tui-notebook>) coords)
  (unless (coords-zero-area? coords)
    (let* ([pan (widget-panel nb)]
           [attr (widget-attributes nb)]
           [fg (widget-text-color nb)]
           [bg (widget-bg-color nb)]
           [lc (or (slot-ref nb 'line-color) (widget-border-color nb))]
           [x0 (coords-get-start-x coords)]
           [w (coords-get-width coords)]
           [y0 (coords-get-start-y coords)]
           [h (coords-get-height coords)]
           [rows (bar-rows nb coords)]
           [box-top (first rows)]
           [label-row (second rows)]
           [line-row (third rows)]
           [box-bottom (fourth rows)]
           [top? (eq? (slot-ref nb 'tab-position) 'top)]
           [boxed (slot-ref nb 'boxed)]
           [current (tui-notebook-current nb)]
           [hover (slot-ref nb 'hover)])

      ;; Draw STR at line Y, column X of the line, in the colours FG
      ;; on BG with attributes A, cut off at the end of the line.  A
      ;; line outside the widget, as when it is too short for the box,
      ;; is not drawn.
      (define (put y x str fg bg a)
        (let ([room (- w x)])
          (when (and y (<= y0 y) (< y (+ y0 h)) (positive? room) (>= x 0))
            (let ([str (if (> (string-width str) room)
                           (string-trim-right-to-width str room)
                           str)])
              (attr-set! pan a (color-indices-get-color-pair-index fg bg))
              (addstr pan str #:y y #:x (+ x0 x))))))

      ;; Draw a label, or the box around one, as put does, but keep
      ;; clear of the corner at the end of the line.  A label that
      ;; does not fit ends with an ellipsis.
      (define (put-tab y x str fg bg a)
        (let ([room (- w 1 x)])
          (when (positive? room)
            (put y x
                 (if (> (string-width str) room)
                     (string-append (string-trim-right-to-width str (1- room)) "…")
                     str)
                 fg bg a))))

      ;; The line, with its corners.
      (put line-row 0
           (string-append (if top? "┌" "└")
                          (make-string (max 0 (- w 2)) #\─)
                          (if (> w 1) (if top? "┐" "┘") ""))
           lc bg attr)

      (for-each
       (lambda (label start i)
         (let* ([lw (string-width label)]
                [left (- start 2)]
                [right (+ start lw 1)]
                [text (string-append " " label " ")]
                [cur (eqv? i current)])
           (when (and boxed cur)
             (let ([edge (make-string (max 0 (- right left 1)) #\─)])
               (put-tab box-top left (string-append "┌" edge "┐") lc bg attr)
               (put-tab box-bottom left (string-append "└" edge "┘") lc bg attr)
               (if top?
                   (begin
                     (put-tab label-row left "│" lc bg attr)
                     (put-tab label-row right "│" lc bg attr)
                     (put-tab line-row left "┴" lc bg attr)
                     (put-tab line-row right "┴" lc bg attr))
                   (begin
                     (put-tab line-row left "┤" lc bg attr)
                     (put-tab line-row right "├" lc bg attr)))))
           (cond
            [(eqv? i hover)
             (put-tab label-row (1- start) text bg fg attr)]
            [(and cur (not boxed))
             (put-tab label-row (1- start) text
                  (slot-ref nb 'current-color) bg (logior attr A_BOLD))]
            [else
             (put-tab label-row (1- start) text fg bg attr)])))
       (tui-notebook-labels nb)
       (tab-starts nb)
       (iota (tui-notebook-length nb))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events

(define (tab-at nb y x)
  "The index of the tab at line Y, column X of the panel, or #f.  A tab
is its label and the space either side, on any line of the tab bar."
  (let* ([coords (widget-content-coords nb)]
         [rows (filter identity (bar-rows nb coords))]
         [col (- x (coords-get-start-x coords))])
    (and (memv y rows)
         (list-index (lambda (label start)
                       (and (<= (1- start) col)
                            (<= col (+ start (string-width label)))
                            ;; The last column is the corner.
                            (< col (1- (coords-get-width coords)))))
                     (tui-notebook-labels nb)
                     (tab-starts nb)))))

(define (set-hover! nb i)
  (unless (eqv? i (slot-ref nb 'hover))
    (slot-set! nb 'hover i)
    (widget-render! nb)))

(define (handle-mouse nb m)
  "Act on the mouse event M, a list (ID X Y Z BUTTONS).  Return #t if
the notebook used it."
  (let* ([pos (mouse-trafo (widget-panel nb) (third m) (second m) #f)]
         [i (and pos (tab-at nb (car pos) (cadr pos)))])
    (set-hover! nb i)
    (cond
     [(and i (mouse-press? (fifth m)))
      (tui-notebook-set-current! nb i)
      #t]
     ;; The pointer merely passing over is not used up, so that other
     ;; widgets also see where it went.
     [else #f])))

(define (handle-key nb c)
  (let ([n (tui-notebook-length nb)]
        [i (tui-notebook-current nb)])
    (cond
     [(zero? n) #f]
     [(and (char? c) (char<=? #\1 c #\9)
           (< (- (char->integer c) (char->integer #\1)) n))
      (tui-notebook-set-current! nb (- (char->integer c) (char->integer #\1)))
      #t]
     [(eqv? c KEY_LEFT)
      (tui-notebook-set-current! nb (modulo (1- i) n))
      #t]
     [(eqv? c KEY_RIGHT)
      (tui-notebook-set-current! nb (modulo (1+ i) n))
      #t]
     [else #f])))

(define-method (widget-handle-event (nb <tui-notebook>) event)
  (cond
   ;; A hidden notebook still gets resize and symbolic events, so that
   ;; it follows its layout while hidden.
   [(and (widget-hidden? nb) (or (kbd-event? event) (mouse-event? event))) #f]
   [(kbd-event? event) (handle-key nb (event-get-data event))]
   [(mouse-event? event) (handle-mouse nb (event-get-data event))]
   [else (next-method)]))
