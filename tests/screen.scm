;;; (tests screen) -- unit testing code that draws on a terminal

;;; Tests run ncurses on a screen made with newterm that writes to a
;;; temporary file instead of a terminal, so they need no terminal and
;;; can run under `make check'.  They check what is on the screen by
;;; reading curscr, ncurses' own copy of what the terminal shows, with
;;; every panel drawn in its place.
;;;
;;;   (with-test-screen (24 80)
;;;     (let ([menu (tui-list-menu-new 0 0 5 20 '("A" "B"))])
;;;       (test-equal "A" (screen-line 0))
;;;       (press menu KEY_DOWN)
;;;       (test-equal '(list-menu-change ...) (take-symbolic-actions!))))

(define-module (tests screen)
  #:use-module (ncurses curses)
  #:use-module (ncurses panel)
  #:use-module (pip-tui event)
  #:use-module (pip-tui pip-colors)
  #:use-module ((pip-tui unistring) #:select (string-width))
  #:use-module (pip-tui action-map)
  #:use-module (pip-tui tui-widget)
  #:export (call-with-test-screen
            with-test-screen
            screen-refresh!
            screen-line
            screen-lines
            screen-region
            screen-find
            screen-colors
            screen-attributes
            press
            click
            take-symbolic-actions!))

(define (call-with-test-screen lines cols proc)
  "Make an ncurses screen of LINES lines and COLS columns that writes to
a temporary file, call PROC with no arguments, then remove the screen.
Return what PROC returns."
  (let* ([tmpl (string-append (or (getenv "TMPDIR") "/tmp") "/pip-tui-test-XXXXXX")]
         [out (mkstemp! tmpl)]
         [in (open-input-file "/dev/null")]
         [old-lines (getenv "LINES")]
         [old-cols (getenv "COLUMNS")]
         [scr #f])
    (dynamic-wind
      (lambda ()
        ;; ncurses takes the screen size from LINES and COLUMNS when
        ;; it cannot ask the terminal.
        (setenv "LINES" (number->string lines))
        (setenv "COLUMNS" (number->string cols))
        (set! scr (newterm "xterm-256color" out in))
        (start-color!)
        (color-pairs-reset!)
        ;; Forget symbolic actions left over from earlier tests.
        (take-symbolic-actions!))
      proc
      (lambda ()
        (endwin)
        (delscreen scr)
        (close-port out)
        (close-port in)
        (delete-file tmpl)
        (if old-lines (setenv "LINES" old-lines) (unsetenv "LINES"))
        (if old-cols (setenv "COLUMNS" old-cols) (unsetenv "COLUMNS"))))))

(define-syntax-rule (with-test-screen (lines cols) body ...)
  (call-with-test-screen lines cols (lambda () body ...)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Reading the screen

(define (screen-refresh!)
  "Draw the panels on the screen, as the main loop does."
  (update-panels)
  (doupdate))

(define (cell y x)
  (inch (curscr) #:y y #:x x))

(define (cell-string y x)
  (apply string (xchar-chars (cell y x))))

(define (row-string y x width)
  "The text of WIDTH columns of line Y from column X.  A wide character
fills two cells, and ncurses reports it in both, so the second cell is
skipped."
  (let loop ([col x] [acc '()])
    (if (>= col (+ x width))
        (string-concatenate-reverse acc)
        (let ([str (cell-string y col)])
          (loop (+ col (max 1 (string-width str))) (cons str acc))))))

(define (screen-line y)
  "Return line Y of the screen as a string, without trailing spaces."
  (screen-refresh!)
  (string-trim-right (row-string y 0 (cadr (getmaxyx (curscr))))))

(define (screen-lines)
  "Return every line of the screen, without trailing spaces."
  (map screen-line (iota (car (getmaxyx (curscr))))))

(define (screen-region y x height width)
  "Return the HEIGHT lines of WIDTH columns whose top-left corner is at
line Y, column X, as a list of strings, keeping trailing spaces."
  (screen-refresh!)
  (map (lambda (row) (row-string row x width))
       (iota height y)))

(define (screen-find str)
  "Return the position (Y X) of the first place STR appears on the
screen, or #f."
  (let loop ([y 0] [lines (screen-lines)])
    (cond
     [(null? lines) #f]
     [(string-contains (car lines) str)
      ;; Wide characters before the match take two columns each.
      => (lambda (i) (list y (string-width (substring (car lines) 0 i))))]
     [else (loop (1+ y) (cdr lines))])))

(define (screen-colors y x)
  "Return the colours of the cell at line Y, column X as a list of two
xterm colour indices (FOREGROUND BACKGROUND)."
  (screen-refresh!)
  (pair-content (xchar-color (cell y x))))

(define (screen-attributes y x)
  "Return the ncurses attributes, such as A_BOLD, of the cell at line Y,
column X."
  (screen-refresh!)
  (xchar-attr (cell y x)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Input

(define (dispatch target event)
  (if (action-map? target)
      (action-map-process-event target event)
      (widget-handle-event target event)))

(define (press target . keys)
  "Send KEYS, characters or ncurses key codes, one after another to
TARGET, a widget or an action map.  Return what handling the last one
returned."
  (let loop ([keys keys] [result #f])
    (if (null? keys)
        result
        (loop (cdr keys) (dispatch target (kbd-event-new (car keys)))))))

(define* (click target y x #:optional (buttons BUTTON1_CLICKED))
  "Send a mouse event at screen line Y, column X to TARGET, a widget or
an action map.  BUTTONS defaults to a click of the first button."
  (dispatch target (mouse-event-new (list 0 x y 0 buttons))))

(define dequeue-symbolic-action
  (@@ (pip-tui tui-action) dequeue-symbolic-action))

(define (take-symbolic-actions!)
  "Remove the symbolic actions that widgets have queued, and return
them as a list of (SYMBOL . DATA), oldest first."
  (let loop ([acc '()])
    (let ([a (dequeue-symbolic-action)])
      (if a
          (loop (cons a acc))
          (reverse acc)))))
