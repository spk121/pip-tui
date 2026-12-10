(define-module (pip-tui tui-menubar)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (pip-tui data-lib)
  #:use-module (pip-tui event)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui tui-label)
  #:use-module (pip-tui typecheck)
  #:export (<tui-menubar>
            tui-menubar?
            tui-menubar-new
            tui-menubar-key-label-alist
            tui-menubar-set-key-label-alist!
            tui-menubar-action-handler

            ;; Older names, kept for existing programs.
            tui-menubar-get-key-label-alist
            tui-menubar-hide
            tui-menubar-show
            tui-menubar-resize
            %tui-menubar-get-panel))

;;; tui-menubar

;;; A tui-menubar is a one-line menu of keys and labels, like
;;;   X) INSPECT  R) DROP  C) CYCLE DAMAGE  Q) FAV
;;; It is a label whose text is made from its key-label alist.  When a
;;; listed key is pressed, it enqueues the symbolic action
;;;   (menubar-keypress KEY LABEL MENUBAR)

;;; Properties, in addition to those of <tui-label>:
;;; key-label-alist   an alist from ncurses keys (characters or key
;;;                   codes) to short labels

(define-class <tui-menubar> (<tui-label>)
  (key-label-alist #:init-keyword #:key-label-alist #:init-value '()))

(define (tui-menubar? x)
  (is-a? x <tui-menubar>))

(define (check-key-label-alist who kv)
  (check-type who (lambda (kv)
                    (and (list? kv)
                         (and-map (lambda (e) (and (pair? e)
                                                 (or (char? (car e))
                                                     (exact-integer? (car e)))))
                                kv)))
              kv "an alist of keys, characters or key codes, and labels"))

(define (tui-menubar-new y x height width . properties)
  "Create a menubar of HEIGHT lines and WIDTH columns with its top-left
corner at line Y, column X.  PROPERTIES are keywords and values, such as
#:key-label-alist '((#\\x . \"SLEEP\"))."
  (check-key-label-alist "tui-menubar-new"
                         (get-keyword #:key-label-alist properties '()))
  (apply make <tui-menubar> #:y y #:x x #:height height #:width width
         properties))

(define-widget-property key-label-alist
  tui-menubar-key-label-alist tui-menubar-set-key-label-alist!
  check-key-label-alist)

(define (key-label-alist->string kv)
  "Render an alist whose CARs are ncurses keys and whose CDRs are short
strings into a string like 'X) INSPECT  R) DROP  C) CYCLE DAMAGE'."
  (string-join (map (lambda (entry)
                      (string-append (keyname (car entry))
                                     ") "
                                     (->string (cdr entry))))
                    kv)
               "  "))

(define-method (tui-label-display-text (w <tui-menubar>))
  (key-label-alist->string (slot-ref w 'key-label-alist)))

(define-method (widget-handle-event (w <tui-menubar>) event)
  (cond
   [(kbd-event? event)
    ;; If the key is in the key-label alist, enqueue a signal and
    ;; return #t so that no other widget gets the key.
    (let* ([key (event-get-data event)]
           [label (assoc-ref (slot-ref w 'key-label-alist) key)])
      (when label
        (enqueue-symbolic-action 'menubar-keypress (list key label w)))
      (and label #t))]
   [else
    (next-method)]))

(define tui-menubar-action-handler widget-action-handler)

(define tui-menubar-get-key-label-alist tui-menubar-key-label-alist)
(define tui-menubar-hide widget-hide!)
(define tui-menubar-show widget-show!)
(define tui-menubar-resize widget-resize!)
(define %tui-menubar-get-panel widget-panel)
