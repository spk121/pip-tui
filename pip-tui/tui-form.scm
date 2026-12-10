;;; (pip-tui tui-form) -- fill in a form, outside the main loop

;;; Forms are rare in pip-tui programs, so rather than a widget that
;;; lives in the main loop, tui-form-run sets the main loop aside: it
;;; draws a boxed form above everything else, reads the keyboard itself
;;; with the ncurses form library until the form is submitted or
;;; cancelled, then removes the form, redraws the screen and returns.
;;; Idle events, and so animation and audio, stop while it runs.
;;;
;;; A form is described by a list of fields, each a list of a key, a
;;; label, a width and keywords:
;;;
;;;   '((name "Name" 20 #:default "Nell")
;;;     (level "Level" 3 #:type (TYPE_INTEGER 0 1 50))
;;;     (password "Password" 12 #:password? #t))
;;;
;;;   #:default STRING    the text the field starts with
;;;   #:type (TYPE ARG ...)
;;;                       an ncurses field type and its arguments, as
;;;                       taken by set-field-type!, such as
;;;                       (TYPE_INTEGER 0 1 50) for a whole number
;;;                       from 1 to 50; the form cannot be submitted
;;;                       until the field is valid
;;;   #:password? BOOL    if true, the text is not shown
;;;
;;; In the form:
;;;   Tab, Down             go to the next field
;;;   Shift-Tab, Up         go to the previous field
;;;   Enter                 go to the next field, or on the last field,
;;;                         submit the form
;;;   Escape                cancel the form
;;;   Left, Right, Home, End, Backspace, Delete
;;;                         edit the field
;;;
;;; tui-form-run returns an alist of each field's key and its text,
;;; without trailing spaces, or #f if the form was cancelled, resized,
;;; or does not fit on the screen.

(define-module (pip-tui tui-form)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 optargs)
  #:use-module (ncurses curses)
  #:use-module (ncurses panel)
  #:use-module (ncurses form)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui pip-color-names)
  #:use-module ((pip-tui tui-action) #:select (run-input-hook))
  #:use-module (pip-tui typecheck)
  #:export (tui-form-run))

(define (field-spec? x)
  ;; (KEY LABEL WIDTH KEYWORD VALUE ...)
  (and (list? x) (>= (length x) 3)
       (string? (second x))
       (exact-positive-integer? (third x))
       (let loop ([opts (cdddr x)])
         (or (null? opts)
             (and (keyword? (car opts)) (pair? (cdr opts))
                  (loop (cddr opts)))))))

(define (field-key spec) (first spec))
(define (field-label spec) (second spec))
(define (field-width spec) (third spec))
(define (field-option spec key default)
  (let loop ([opts (cdddr spec)])
    (cond
     [(or (null? opts) (null? (cdr opts))) default]
     [(eq? (car opts) key) (cadr opts)]
     [else (loop (cddr opts))])))

(define HINT "Enter: next   Esc: cancel")
(define INVALID "That is not a valid value.")

;; The procedure that reads each key, given the form's window.  The
;; tests change it to look at the screen while the form is shown.
(define %read-key (make-parameter getch))

(define* (tui-form-run fields #:key (title "") y x
                       (text-color COLOR_INDEX_PIPGREEN1)
                       (bg-color COLOR_INDEX_BLACK)
                       (border-color COLOR_INDEX_PIPGREEN1))
  "Show a form with FIELDS, described above, and let the user fill it
in.  Return an alist of each field's key and its text, or #f if the
form was cancelled, resized, or does not fit.  The form is boxed, with
TITLE on its top border, and centred on the screen unless its top-left
corner is given as Y and X."
  (check-type "tui-form-run" (lambda (fs) (and (pair? fs) (list? fs)
                                               (every field-spec? fs)))
              fields "a list of one or more fields, (KEY LABEL WIDTH KEYWORD VALUE ...)")
  (check-type "tui-form-run" string? title "a string")
  (check-type "tui-form-run" (lambda (n) (or (not n) (exact-integer? n))) y
              "#f or an exact integer")
  (check-type "tui-form-run" (lambda (n) (or (not n) (exact-integer? n))) x
              "#f or an exact integer")
  (let* ([label-w (fold (lambda (f acc) (max acc (string-width (field-label f)))) 0 fields)]
         [field-x (+ label-w 3)]
         [width (max (+ 2 (string-width INVALID) 2)
                     (+ 2 (string-width title) 4)
                     (fold (lambda (f acc) (max acc (+ field-x (field-width f) 2))) 0 fields))]
         ;; A blank line, the fields a line apart, a blank line and the
         ;; hint, inside the border.
         [height (+ 2 1 (max 1 (1- (* 2 (length fields)))) 1 1)]
         [size (getmaxyx (stdscr))]
         [y (or y (quotient (- (car size) height) 2))]
         [x (or x (quotient (- (cadr size) width) 2))])
    (if (or (< y 0) (< x 0)
            (> (+ y height) (car size)) (> (+ x width) (cadr size)))
        #f
        (let* ([win (newwin height width y x #:panel #t)]
         [sub (derwin win (- height 2) (- width 2) 1 1)]
         [normal (color-indices-get-color-pair-index text-color bg-color)]
         [ncurses-fields
          (map (lambda (f i)
                 (let ([nf (new-field 1 (field-width f) (1+ (* 2 i)) (1- field-x) 0 0)])
                   (set-field-fore! nf (color-pair normal))
                   (set-field-back! nf (logior A_UNDERLINE (color-pair normal)))
                   (field-opts-off! nf O_AUTOSKIP)
                   (when (field-option f #:password? #f)
                     (field-opts-off! nf O_PUBLIC))
                   (let ([type (field-option f #:type #f)])
                     (when type
                       (apply set-field-type! nf type)))
                   (set-field-buffer! nf 0 (field-option f #:default ""))
                   nf))
               fields (iota (length fields)))]
         [form (new-form ncurses-fields)]
         [old-cursor (curs-set 1)])

    (define (message! str)
      ;; Show STR, or the hint, on the bottom line.  The labels and
      ;; this line are drawn in the form's sub-window, because posting
      ;; the form clears it.
      (attr-set! sub A_NORMAL normal)
      (move sub (- height 3) 0)
      (addstr sub (make-string (- width 2) #\space))
      (addstr sub str #:y (- height 3) #:x 1))

    (define (draw!)
      (bkgd win (color normal #\space))
      (attr-set! win A_NORMAL (color-indices-get-color-pair-index border-color bg-color))
      (box win 0 0)
      (unless (string-null? title)
        (addstr win (string-append " " title " ") #:y 0 #:x 2))
      (attr-set! sub A_NORMAL normal)
      (for-each (lambda (f i)
                  (addstr sub (field-label f) #:y (1+ (* 2 i)) #:x 1))
                fields (iota (length fields)))
      (message! HINT))

    (define (refresh!)
      (pos-form-cursor form)
      (update-panels)
      (doupdate))

    (define (values-alist)
      (map (lambda (f nf)
             (cons (field-key f) (string-trim-right (field-buffer nf 0))))
           fields ncurses-fields))

    (define (last-field?)
      (= (field-index (current-field form)) (1- (length fields))))

    (define (request! req)
      ;; Make a request of the form, and say so if a field's text is
      ;; not valid.  form-driver raises an error for an invalid field
      ;; instead of returning E_INVALID_FIELD.
      (let ([ret (catch 'misc-error
                   (lambda () (form-driver form req))
                   (lambda (key subr msg . rest)
                     (if (and (string? msg) (string-contains msg "invalid"))
                         E_INVALID_FIELD
                         (apply throw key subr msg rest))))])
        (when (eqv? ret E_INVALID_FIELD)
          (message! INVALID))
        ret))

    (keypad! win #t)
    (set-form-win! form win)
    (set-form-sub! form sub)
    (post-form form)
    (draw!)
    (refresh!)

    (let ([result
           (let loop ()
             (let ([c ((%read-key) win)])
               (run-input-hook c)
               (unless (eqv? c KEY_RESIZE) (message! HINT))
               (cond
                ;; Escape, or no input at all, as when the terminal
                ;; has gone, cancels.
                [(or (not c) (eqv? c #\esc)) #f]
                [(eqv? c KEY_RESIZE) 'resize]
                [(or (eqv? c KEY_ENTER) (eqv? c #\newline) (eqv? c #\return))
                 (if (last-field?)
                     (if (eqv? (request! REQ_VALIDATION) E_OK)
                         (values-alist)
                         (begin (refresh!) (loop)))
                     (begin
                       (when (eqv? (request! REQ_NEXT_FIELD) E_OK)
                         (request! REQ_END_LINE))
                       (refresh!) (loop)))]
                [else
                 (let ([req (cond
                             [(or (eqv? c #\tab) (eqv? c KEY_DOWN)) REQ_NEXT_FIELD]
                             [(or (eqv? c KEY_BTAB) (eqv? c KEY_UP)) REQ_PREV_FIELD]
                             [(eqv? c KEY_LEFT) REQ_PREV_CHAR]
                             [(eqv? c KEY_RIGHT) REQ_NEXT_CHAR]
                             [(eqv? c KEY_HOME) REQ_BEG_LINE]
                             [(eqv? c KEY_END) REQ_END_LINE]
                             [(or (eqv? c KEY_BACKSPACE) (eqv? c #\backspace)
                                  (eqv? c #\delete))
                              REQ_DEL_PREV]
                             [(eqv? c KEY_DC) REQ_DEL_CHAR]
                             [(char? c) c]
                             [else #f])])
                   (when req
                     (when (and (eqv? (request! req) E_OK)
                                (memv req (list REQ_NEXT_FIELD REQ_PREV_FIELD)))
                       (request! REQ_END_LINE)))
                   (refresh!)
                   (loop))])))])
      ;; Take the form away and repaint what was under it.
      (unpost-form form)
      (free-form form)
      (for-each free-field ncurses-fields)
      (hide-panel win)
      (curs-set old-cursor)
      (touchwin (stdscr))
      (panels-for-each touchwin)
      (update-panels)
      (doupdate)
      (if (eq? result 'resize)
          (begin (ungetch KEY_RESIZE) #f)
          result))))))
