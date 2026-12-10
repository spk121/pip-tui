;;; (pip-tui tui-list-menu) -- a scrolling list of one-line entries

;;; A tui-list-menu shows a vertical list of entries, one per line, and
;;; lets the user choose one with the keyboard or the mouse:
;;;
;;;   Up, Down          move to the previous or next enabled entry
;;;   Page Up, Page Down  move by a screenful
;;;   Home, End         move to the first or last enabled entry
;;;   Left, Right       scroll sideways, for entries wider than the menu
;;;   Enter             choose the current entry
;;;   mouse click       choose the clicked entry
;;;   mouse wheel       move up or down
;;;
;;; Disabled entries are drawn in disabled-color and cannot be chosen;
;;; the cursor skips them.  The current entry is drawn in reverse.
;;;
;;; When there are more entries than lines, the right-hand column shows
;;; ↑ on the top line if entries are hidden above, and ↓ on the bottom
;;; line if entries are hidden below.  An entry cut off at the right or,
;;; when scrolled sideways, at the left is marked with an ellipsis; an
;;; entry scrolled out of sight altogether shows only the ellipsis.
;;;
;;; The menu sends these symbolic actions:
;;;   (list-menu-select INDEX LABEL MENU)  an entry was chosen
;;;   (list-menu-change INDEX LABEL MENU)  the cursor moved to an entry
;;;
;;; To share the keyboard with other widgets, register the menu with
;;; action-map-add-focusable!: it then gets keys only while it has the
;;; focus, and a click on it asks for the focus.  Give it a
;;; #:focus-border-color, or a #:unfocused-highlight-color if it has no
;;; border, so the user can see which widget has the focus.

;;; Entries
;;;
;;; The entries are given as a list.  Each element is either a string,
;;; or a list of a string followed by keywords and values:
;;;
;;;   '("Syrette" "RadFlush" ("Iodex" #:disabled #t) ("Joy" #:data joy))
;;;
;;;   #:disabled BOOL   if true, the entry cannot be chosen
;;;   #:data VALUE      any value to keep with the entry
;;;
;;; Procedures that take an entry REF accept either its index, counting
;;; from 0, or its label, which means the first entry with that label.
;;;
;;; tui-list-menu-set-entries! replaces the entries and puts the cursor
;;; back on the first one.  tui-list-menu-update-entries! replaces them
;;; as new contents of the same list, such as the latest result of a
;;; query: the cursor stays on the entry it was on, matched by its #:data
;;; value or else its label, and the menu stays scrolled where it was.

;;; Description and info menus
;;;
;;; A description menu is a list menu with two columns: each entry has
;;; a label, called its key, and a value.  Its entries may also be
;;; given as pairs or as lists with the value after the key:
;;;
;;;   '(("Strength" . "5") ("Resilience" "7" #:disabled #t) "Grit")
;;;
;;; The keys are in a column as wide as the widest key, but no more
;;; than half the menu, or #:key-width columns; the values follow after
;;; #:column-gap columns.  In a description menu each value is on one
;;; line, and is cut off or scrolled sideways if it is too wide.  An
;;; info menu, made with tui-info-menu-new or #:wrap? #t, word-wraps
;;; long values instead, so its entries may each take several lines.
;;;
;;; Alphabetical order
;;;
;;; With #:alphabetical? #t the entries are kept sorted by label, also
;;; as entries are added; an index given to tui-list-menu-insert! is
;;; ignored.  tui-alphabetical-list-menu-new makes such a menu.  The
;;; order depends on #:collation:
;;;
;;;   'locale        the rules of the program's current locale, as set
;;;                  by setlocale (the default)
;;;   'codepoint     Unicode code point order, the same in every locale:
;;;                  all capitals before all small letters, and accented
;;;                  letters after Z
;;;   "sv_SE.UTF-8"  the rules of a named locale, which must be
;;;                  installed
;;;   a locale       a locale object from make-locale, which must
;;;                  include LC_CTYPE as well as LC_COLLATE
;;;
;;; Entries whose labels compare equal stay in the order they were
;;; added.

;;; Properties, in addition to those of <tui-widget>:
;;;
;;; disabled-color             xterm colour index of disabled entries
;;; unfocused-highlight-color  xterm colour index of the current entry's
;;;                            highlight while the menu does not have
;;;                            the focus, or #f to keep text-color
;;; scroll-step                columns moved by Left and Right
;;; alphabetical?              #t to keep the entries in alphabetical
;;;                            order
;;; collation                  the alphabetical order; see above
;;;
;;; Properties of description and info menus, in addition:
;;;
;;; key-width        columns for the keys, or #f to fit the widest key
;;; column-gap       columns between the keys and the values
;;; value-alignment  'left or 'right
;;; wrap?            #t to word-wrap long values, as an info menu does

(define-module (pip-tui tui-list-menu)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ice-9 i18n)
  #:use-module (oop goops)
  #:use-module (ncurses curses)
  #:use-module (ncurses panel)
  #:use-module (pip-tui data-lib)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui coords)
  #:use-module (pip-tui event)
  #:use-module (pip-tui pip-colors)
  #:use-module (pip-tui pip-color-names)
  #:use-module (pip-tui tui-action)
  #:use-module (pip-tui tui-widget)
  #:use-module (pip-tui typecheck)
  #:export (<tui-list-menu>
            tui-list-menu?
            tui-list-menu-new
            tui-alphabetical-list-menu-new

            tui-list-menu-length
            tui-list-menu-labels
            tui-list-menu-set-entries!
            tui-list-menu-update-entries!
            tui-list-menu-append!
            tui-list-menu-insert!
            tui-list-menu-remove!
            tui-list-menu-index
            tui-list-menu-label
            tui-list-menu-data
            tui-list-menu-value
            tui-list-menu-set-value!
            tui-list-menu-enabled?
            tui-list-menu-enable!
            tui-list-menu-disable!
            tui-list-menu-current
            tui-list-menu-current-label
            tui-list-menu-set-current!
            tui-list-menu-select!

            tui-list-menu-disabled-color
            tui-list-menu-set-disabled-color!
            tui-list-menu-unfocused-highlight-color
            tui-list-menu-set-unfocused-highlight-color!
            tui-list-menu-scroll-step
            tui-list-menu-set-scroll-step!
            tui-list-menu-alphabetical?
            tui-list-menu-set-alphabetical!
            tui-list-menu-collation
            tui-list-menu-set-collation!

            <tui-description-menu>
            tui-description-menu?
            tui-description-menu-new
            tui-info-menu-new
            tui-description-menu-key-width
            tui-description-menu-set-key-width!
            tui-description-menu-column-gap
            tui-description-menu-set-column-gap!
            tui-description-menu-value-alignment
            tui-description-menu-set-value-alignment!
            tui-description-menu-wrap?
            tui-description-menu-set-wrap!))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Entries

(define-record-type <entry>
  (make-entry label enabled data value)
  entry?
  (label entry-label)
  (enabled entry-enabled? set-entry-enabled!)
  (data entry-data)
  (value entry-value set-entry-value!))

(define (->entry x)
  "Make an entry from X: a string; a pair of strings, the label and the
value; or a list of a string, an optional value string, and keywords."
  (cond
   [(string? x)
    (make-entry x #t #f #f)]
   [(and (pair? x) (string? (car x)) (string? (cdr x)))
    (make-entry (car x) #t #f (cdr x))]
   [(and (pair? x) (string? (car x)))
    (let loop ([plist (if (and (pair? (cdr x)) (string? (cadr x)))
                          (cddr x)
                          (cdr x))]
               [disabled #f]
               [data #f])
      (cond
       [(null? plist)
        (make-entry (car x) (not disabled) data
                    (and (pair? (cdr x)) (string? (cadr x)) (cadr x)))]
       [(and (keyword? (car plist)) (pair? (cdr plist)))
        (case (car plist)
          [(#:disabled) (loop (cddr plist) (cadr plist) data)]
          [(#:data) (loop (cddr plist) disabled (cadr plist))]
          [else (error "tui-list-menu: unknown entry keyword" (car plist))])]
       [else
        (error "tui-list-menu: bad entry" x)]))]
   [else
    (make-entry (->string x) #t #f #f)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Class

(define-class <tui-list-menu> (<tui-widget>)
  (entries #:init-value '())
  (current #:init-value #f)          ; index of the cursor, or #f
  (top #:init-value 0)               ; the first line shown, counting
                                     ; the lines of every entry
  (left #:init-value 0)              ; columns scrolled sideways
  (disabled-color #:init-keyword #:disabled-color
                  #:init-value COLOR_INDEX_PIPGREEN5)
  (unfocused-highlight-color #:init-keyword #:unfocused-highlight-color
                             #:init-value #f)
  (scroll-step #:init-keyword #:scroll-step #:init-value 4)
  (alphabetical #:init-keyword #:alphabetical? #:init-value #f)
  (collation #:init-keyword #:collation #:init-value 'locale))

(define (tui-list-menu? x)
  (is-a? x <tui-list-menu>))

(define (check-entries who lst)
  (check-type who list? lst "a list of entries"))

(define (check-color who c)
  (check-type who (lambda (c) (and (exact-integer? c) (<= 0 c 255))) c
              "a colour index from 0 to 255"))

(define (check-scroll-step who n)
  (check-type who exact-positive-integer? n "a positive exact integer"))

(define (tui-list-menu-new y x height width entries . properties)
  "Create a list menu of HEIGHT lines and WIDTH columns with its
top-left corner at line Y, column X, showing ENTRIES.  PROPERTIES are
keywords and values, such as #:border-type 'border-light."
  (check-entries "tui-list-menu-new" entries)
  (check-scroll-step "tui-list-menu-new" (get-keyword #:scroll-step properties 4))
  (let ([M (apply make <tui-list-menu>
                  #:y y #:x x #:height height #:width width
                  properties)])
    (tui-list-menu-set-entries! M entries)
    M))

(define (tui-alphabetical-list-menu-new y x height width entries . properties)
  "Create a list menu, as tui-list-menu-new does, that keeps its entries
in alphabetical order.  PROPERTIES may include #:collation."
  (apply tui-list-menu-new y x height width entries
         #:alphabetical? #t properties))

(define-widget-property disabled-color
  tui-list-menu-disabled-color tui-list-menu-set-disabled-color!
  check-color)
(define-widget-property unfocused-highlight-color
  tui-list-menu-unfocused-highlight-color
  tui-list-menu-set-unfocused-highlight-color!
  (lambda (who c) (unless (eq? c #f) (check-color who c))))
(define-widget-property scroll-step
  tui-list-menu-scroll-step tui-list-menu-set-scroll-step!
  check-scroll-step)

(define (entries M) (slot-ref M 'entries))
(define (current M) (slot-ref M 'current))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Looking up entries

(define (tui-list-menu-length M)
  "Return the number of entries in the list menu M."
  (length (entries M)))

(define (tui-list-menu-labels M)
  "Return the labels of the entries of the list menu M."
  (map entry-label (entries M)))

(define (tui-list-menu-index M ref)
  "Return the index of the entry REF, an index or a label, of the list
menu M, or #f if there is no such entry."
  (cond
   [(exact-integer? ref)
    (and (< -1 ref (tui-list-menu-length M)) ref)]
   [(string? ref)
    (list-index (lambda (e) (string=? ref (entry-label e))) (entries M))]
   [else #f]))

(define (ref->entry M ref who)
  (let ([i (tui-list-menu-index M ref)])
    (unless i
      (scm-error 'out-of-range who "no such entry: ~s" (list ref) (list ref)))
    (list-ref (entries M) i)))

(define (tui-list-menu-label M ref)
  "Return the label of the entry REF of the list menu M."
  (entry-label (ref->entry M ref "tui-list-menu-label")))

(define (tui-list-menu-data M ref)
  "Return the #:data value of the entry REF of the list menu M, or #f."
  (entry-data (ref->entry M ref "tui-list-menu-data")))

(define (tui-list-menu-value M ref)
  "Return the value of the entry REF of the menu M, or #f if it has
none."
  (entry-value (ref->entry M ref "tui-list-menu-value")))

(define (tui-list-menu-set-value! M ref value)
  "Set the value of the entry REF of the menu M to the string VALUE."
  (check-type "tui-list-menu-set-value!" (lambda (v) (or (not v) (string? v)))
              value "a string or #f")
  (set-entry-value! (ref->entry M ref "tui-list-menu-set-value!") value)
  (update! M))

(define (tui-list-menu-enabled? M ref)
  "Return #t if the entry REF of the list menu M can be chosen."
  (entry-enabled? (ref->entry M ref "tui-list-menu-enabled?")))

(define (tui-list-menu-current M)
  "Return the index of the current entry of the list menu M, or #f if
the menu is empty."
  (current M))

(define (tui-list-menu-current-label M)
  "Return the label of the current entry of the list menu M, or #f if
the menu is empty."
  (and (current M) (entry-label (list-ref (entries M) (current M)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Alphabetical order

(define (collation->less collation)
  "Return a procedure that compares two strings in the order COLLATION
names."
  (cond
   [(eq? collation 'codepoint) string<?]
   [(eq? collation 'locale) string-locale<?]
   [(string? collation)
    ;; The locale's character set is needed too, to read the strings.
    (let ([loc (make-locale (list LC_COLLATE LC_CTYPE) collation)])
      (lambda (a b) (string-locale<? a b loc)))]
   [(locale? collation)
    (lambda (a b) (string-locale<? a b collation))]
   [else
    (error "tui-list-menu: bad collation" collation)]))

(define (sort-entries M lst)
  "Return LST sorted by label if the menu M is alphabetical."
  (if (slot-ref M 'alphabetical)
      (let ([less (collation->less (slot-ref M 'collation))])
        (stable-sort lst (lambda (a b) (less (entry-label a) (entry-label b)))))
      lst))

(define (current-entry M)
  (and (current M) (list-ref (entries M) (current M))))

(define (replace-entries! M lst)
  "Set the entries of the menu M to LST, sorted if the menu is
alphabetical, keeping the cursor on the entry it was on if that entry
is still there, then draw the menu."
  (let ([e (current-entry M)]
        [lst (sort-entries M lst)])
    (slot-set! M 'entries lst)
    (when e
      (slot-set! M 'current (or (list-index (lambda (x) (eq? x e)) lst)
                                (current M))))
    (update! M)))

(define (tui-list-menu-alphabetical? M)
  "Return #t if the list menu M keeps its entries in alphabetical order."
  (slot-ref M 'alphabetical))

(define (tui-list-menu-set-alphabetical! M on)
  "Keep the entries of the list menu M in alphabetical order if ON is
true.  Turning it off leaves the entries in their current order."
  (slot-set! M 'alphabetical (and on #t))
  (replace-entries! M (entries M)))

(define (tui-list-menu-collation M)
  "Return the collation of the list menu M."
  (slot-ref M 'collation))

(define (tui-list-menu-set-collation! M collation)
  "Set the alphabetical order of the list menu M to COLLATION: 'locale,
'codepoint, a locale name or a locale object."
  ;; Check it before keeping it.
  (collation->less collation)
  (slot-set! M 'collation collation)
  (replace-entries! M (entries M)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Changing entries

(define (first-enabled lst)
  (list-index entry-enabled? lst))

(define (nearest-enabled M i)
  "Return the index of the enabled entry nearest to I, looking down
first, or I itself if no entry is enabled, or #f if there are none."
  (let* ([lst (entries M)]
         [n (length lst)])
    (cond
     [(zero? n) #f]
     [else
      (let ([i (max 0 (min i (1- n)))])
        (or (find (lambda (j) (entry-enabled? (list-ref lst j))) (iota (- n i) i))
            (find (lambda (j) (entry-enabled? (list-ref lst j))) (reverse (iota i)))
            i))])))

(define (fix-current! M)
  "Keep the cursor on an entry, preferably an enabled one."
  (let ([c (current M)])
    (slot-set! M 'current
               (and (pair? (entries M))
                    (if (and c (< c (tui-list-menu-length M))
                             (entry-enabled? (list-ref (entries M) c)))
                        c
                        (nearest-enabled M (or c 0)))))))

(define (update! M)
  "Keep the cursor on an entry, preferably an enabled one, scroll so
that it is shown, then draw the menu."
  (fix-current! M)
  (scroll-to-current! M)
  (widget-render! M))

(define (tui-list-menu-set-entries! M lst)
  "Replace the entries of the list menu M with LST, and put the cursor
on the first enabled entry."
  (check-entries "tui-list-menu-set-entries!" lst)
  (let ([es (sort-entries M (map ->entry lst))])
    (slot-set! M 'entries es)
    (slot-set! M 'current (and (pair? es) (or (first-enabled es) 0)))
    (slot-set! M 'top 0)
    (slot-set! M 'left 0)
    (update! M)))

(define (entry-identity e)
  "What an entry is matched by when the entries are replaced: its #:data
value if it has one, or else its label."
  (or (entry-data e) (entry-label e)))

(define (tui-list-menu-update-entries! M lst)
  "Replace the entries of the list menu M with LST, as for new contents
of the same list.  The cursor stays on the entry it was on, found by
its #:data value if it has one or else by its label; if that entry is
gone, it stays at the same place in the list.  The menu stays
scrolled where it was.  If the entry under the cursor changes, or its
label or value does, the menu sends list-menu-change."
  (check-entries "tui-list-menu-update-entries!" lst)
  (let* ([old (and (current M) (list-ref (entries M) (current M)))]
         [es (sort-entries M (map ->entry lst))]
         [i (and old
                 (list-index (lambda (e)
                               (equal? (entry-identity e) (entry-identity old)))
                             es))])
    (slot-set! M 'entries es)
    (slot-set! M 'current (and (pair? es)
                               (or i
                                   (and (current M) (min (current M) (1- (length es))))
                                   0)))
    (fix-current! M)
    ;; Scroll only if the current entry is out of view, so that a tall
    ;; entry scrolled partway through stays where it was.
    (if (current-shown? M)
        (begin (clamp-top! M) (clamp-left! M))
        (scroll-to-current! M))
    (widget-render! M)
    (let ([new (and (current M) (list-ref (entries M) (current M)))])
      (when (and new
                 (not (and old
                           (equal? (entry-identity new) (entry-identity old))
                           (equal? (entry-label new) (entry-label old))
                           (equal? (entry-value new) (entry-value old)))))
        (send! M 'list-menu-change)))))

(define* (tui-list-menu-insert! M entry #:optional index)
  "Insert ENTRY, a string or a list of a string and keywords, into the
list menu M before the entry at INDEX, or at the end if INDEX is not
given.  In an alphabetical menu, the entry goes in its alphabetical
place instead.  The cursor stays on the entry it was on."
  (check-type "tui-list-menu-insert!" (lambda (i) (or (not i) (exact-integer? i)))
              index "an exact integer")
  (let* ([n (tui-list-menu-length M)]
         ;; An alphabetical menu ignores the index, so that an entry
         ;; whose label equals others' goes after them.
         [i (if (and index (not (slot-ref M 'alphabetical)))
                (max 0 (min index n))
                n)])
    (replace-entries! M (append (take (entries M) i)
                                (list (->entry entry))
                                (drop (entries M) i)))))

(define (tui-list-menu-append! M entry)
  "Add ENTRY, a string or a list of a string and keywords, to the end
of the list menu M."
  (tui-list-menu-insert! M entry))

(define (tui-list-menu-remove! M ref)
  "Remove the entry REF, an index or a label, from the list menu M."
  (let ([i (tui-list-menu-index M ref)]
        [c (current M)])
    (unless i
      (scm-error 'out-of-range "tui-list-menu-remove!" "no such entry: ~s"
                 (list ref) (list ref)))
    (slot-set! M 'entries
               (append (take (entries M) i) (drop (entries M) (1+ i))))
    ;; The cursor stays on the same entry, or moves to the next one if
    ;; it was on the removed entry.
    (when (and c (> c i))
      (slot-set! M 'current (1- c)))
    (update! M)))

(define (tui-list-menu-enable! M ref)
  "Let the entry REF of the list menu M be chosen."
  (set-entry-enabled! (ref->entry M ref "tui-list-menu-enable!") #t)
  (update! M))

(define (tui-list-menu-disable! M ref)
  "Stop the entry REF of the list menu M from being chosen.  If it is
the current entry, the cursor moves to the nearest enabled entry."
  (set-entry-enabled! (ref->entry M ref "tui-list-menu-disable!") #f)
  (update! M))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The cursor

(define (send! M sym)
  (let ([c (current M)])
    (enqueue-symbolic-action sym (list c (entry-label (list-ref (entries M) c)) M))))

(define (move-to! M i)
  "Put the cursor on the entry with index I, if it is enabled."
  (when (and (< -1 i (tui-list-menu-length M))
             (entry-enabled? (list-ref (entries M) i))
             (not (eqv? i (current M))))
    (slot-set! M 'current i)
    (scroll-to-current! M)
    (widget-render! M)
    (send! M 'list-menu-change)))

(define (tui-list-menu-set-current! M ref)
  "Put the cursor on the entry REF, an index or a label, of the list
menu M, if it is enabled."
  (let ([i (tui-list-menu-index M ref)])
    (when i (move-to! M i))))

(define (tui-list-menu-select! M)
  "Choose the current entry of the list menu M, as if Enter were
pressed.  Return #t if an entry was chosen."
  (let ([c (current M)])
    (and c
         (entry-enabled? (list-ref (entries M) c))
         (begin (send! M 'list-menu-select) #t))))

(define (step M delta)
  "Return the index of the enabled entry DELTA entries away from the
cursor, or past it if that one is disabled, or the farthest enabled
entry in that direction if DELTA runs off the end, or #f."
  (let* ([lst (entries M)]
         [n (length lst)]
         [c (or (current M) 0)]
         [dir (if (negative? delta) -1 1)]
         [target (max 0 (min (1- n) (+ c delta)))]
         [enabled? (lambda (j) (entry-enabled? (list-ref lst j)))])
    ;; Look from the target onwards, then back towards the cursor.
    (or (find enabled? (if (positive? dir)
                           (iota (- n target) target)
                           (reverse (iota (1+ target)))))
        (find enabled? (if (positive? dir)
                           (reverse (iota (max 0 (- target c 1)) (1+ c)))
                           (iota (max 0 (- c target 1)) (1+ target)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Lines of an entry
;;
;; An entry is drawn as one or more lines.  The list menu draws each
;; label on one line; menus made from it can draw an entry on several.

(define-generic list-menu-entry-lines)

(define-method (list-menu-entry-lines (M <tui-list-menu>) e width)
  "Return the lines that show the entry E of the menu M in WIDTH
columns, as a list of strings.  Lines wider than WIDTH are cut off or
scrolled sideways when drawn."
  (list (entry-label e)))

(define (entry-height M e width)
  (max 1 (length (list-menu-entry-lines M e width))))

(define (lines-from M i width)
  "The number of lines that the entries from index I to the end need."
  (fold (lambda (e acc) (+ acc (entry-height M e width)))
        0 (drop (entries M) (min i (tui-list-menu-length M)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Scrolling

(define (view-height M)
  (coords-get-height (widget-content-coords M)))

(define (content-width M)
  (coords-get-width (widget-content-coords M)))

(define (overflows? M)
  (> (lines-from M 0 (content-width M)) (view-height M)))

(define (text-width M)
  "The columns available for the entries: the content width less the
column for the ↑ and ↓ markers, if they are needed."
  (let ([w (content-width M)])
    (max 0 (if (overflows? M) (1- w) w))))

(define (widest M width)
  (fold (lambda (e acc)
          (fold (lambda (line acc) (max acc (string-width line)))
                acc (list-menu-entry-lines M e width)))
        0 (entries M)))

(define (clamp-left! M)
  (let ([w (text-width M)])
    (slot-set! M 'left
               (max 0 (min (slot-ref M 'left) (- (widest M w) w))))))

(define (entry-start M i width)
  "The line on which the entry with index I starts."
  (fold (lambda (e acc) (+ acc (entry-height M e width))) 0 (take (entries M) i)))

(define (clamp-top! M)
  "Keep the view on the lines there are, without blank lines at the
bottom if lines are hidden above."
  (let ([h (view-height M)]
        [w (text-width M)])
    (slot-set! M 'top
               (max 0 (min (slot-ref M 'top) (- (lines-from M 0 w) h))))))

(define (scroll-to-current! M)
  "Scroll so that the current entry shows, or as much of it as fits,
from its first line."
  (let* ([h (view-height M)]
         [w (text-width M)]
         [c (current M)])
    (when (and c (positive? h))
      (let* ([start (entry-start M c w)]
             [end (+ start (entry-height M (list-ref (entries M) c) w))]
             [top (slot-ref M 'top)])
        (cond
         [(< start top) (slot-set! M 'top start)]
         [(> end (+ top h)) (slot-set! M 'top (min start (- end h)))])))
    (clamp-top! M)
    (clamp-left! M)))

(define (current-shown? M)
  "Whether any line of the current entry is in view."
  (let* ([h (view-height M)]
         [w (text-width M)]
         [c (current M)])
    (and c (positive? h)
         (let* ([start (entry-start M c w)]
                [end (+ start (entry-height M (list-ref (entries M) c) w))]
                [top (slot-ref M 'top)])
           (and (< start (+ top h)) (> end top))))))

(define (scroll-lines! M delta)
  (slot-set! M 'top (+ (slot-ref M 'top) delta))
  (clamp-top! M)
  (widget-render! M))

(define (current-runs-off? M dir)
  "Whether the current entry runs off the top (DIR -1) or the bottom
(DIR 1) of the view, so that moving that way should scroll through it
rather than leave it."
  (let ([c (current M)]
        [h (view-height M)]
        [w (text-width M)]
        [top (slot-ref M 'top)])
    (and c
         (let* ([start (entry-start M c w)]
                [end (+ start (entry-height M (list-ref (entries M) c) w))])
           (if (negative? dir)
               (< start top)
               (> end (+ top h)))))))

(define (page-delta M dir)
  "The number of entries, at least one, to move from the cursor in the
direction DIR (1 or -1) to go a screenful."
  (let ([h (view-height M)]
        [w (text-width M)]
        [n (tui-list-menu-length M)])
    (let loop ([i (+ (or (current M) 0) dir)] [k 0] [lines 0])
      (if (or (< i 0) (>= i n))
          (max 1 k)
          (let ([lines (+ lines (entry-height M (list-ref (entries M) i) w))])
            (if (> lines h)
                (max 1 k)
                (loop (+ i dir) (1+ k) lines)))))))

(define (entry-at-row M row)
  "The index of the entry drawn on line ROW of the content, or #f."
  (let ([w (text-width M)]
        [n (tui-list-menu-length M)]
        [line (+ row (slot-ref M 'top))])
    (let loop ([i 0] [y 0])
      (and (< i n)
           (let ([y2 (+ y (entry-height M (list-ref (entries M) i) w))])
             (if (< line y2) i (loop (1+ i) y2)))))))

(define (scroll-sideways! M delta)
  (let ([old (slot-ref M 'left)])
    (slot-set! M 'left (+ old delta))
    (clamp-left! M)
    (unless (= old (slot-ref M 'left))
      (widget-render! M))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Drawing

(define (string-drop-width str n)
  "Return STR without its first N columns.  A wide character cut in
two is replaced by a space."
  (let loop ([i 0] [w 0])
    (cond
     [(>= w n)
      (string-append (make-string (- w n) #\space) (substring str i))]
     [(>= i (string-length str)) ""]
     [else
      (loop (1+ i) (+ w (string-width (string (string-ref str i)))))])))

(define (fit-label label left width)
  "Return the part of LABEL shown in WIDTH columns when scrolled LEFT
columns sideways, padded with spaces to WIDTH, with an ellipsis where
text is cut off."
  (if (<= width 0)
      ""
      (fit-label* label left width)))

(define (fit-label* label left width)
  (let* ([shown (string-drop-width label left)]
         [cut-left (and (positive? left)
                        (positive? (string-width label)))]
         [cut-right (> (string-width shown) width)]
         [shown (if cut-right
                    (string-append (string-trim-right-to-width shown (1- width)) "…")
                    shown)]
         ;; A label scrolled out of sight altogether still shows the
         ;; ellipsis, so the entry does not look empty.
         [shown (if cut-left
                    (string-append "…" (string-drop-width shown 1))
                    shown)])
    (string-append shown (make-string (max 0 (- width (string-width shown))) #\space))))

(define (draw-line M pan y x width str fg bg)
  (when (positive? width)
    (attr-set! pan (widget-attributes M) (color-indices-get-color-pair-index fg bg))
    (addstr pan str #:y y #:x x)))

(define-method (widget-draw (M <tui-list-menu>) coords)
  (let* ([pan (widget-panel M)]
         [y0 (coords-get-start-y coords)]
         [x0 (coords-get-start-x coords)]
         [h (coords-get-height coords)]
         [w (text-width M)]
         [top (slot-ref M 'top)]
         [left (slot-ref M 'left)]
         [fg (widget-text-color M)]
         [bg (widget-bg-color M)]
         [hl (if (widget-focused? M)
                 fg
                 (or (slot-ref M 'unfocused-highlight-color) fg))]
         [lst (entries M)]
         [n (length lst)])
    ;; Draw the lines of the entries that show, from line TOP down.
    (let loop ([i 0] [row (- top)])
      (when (and (< i n) (< row h))
        (let* ([e (list-ref lst i)]
               [lines (list-menu-entry-lines M e w)]
               [lines (if (null? lines) '("") lines)]
               [colors (cond
                        [(eqv? i (current M))
                         (list (if (entry-enabled? e) bg (slot-ref M 'disabled-color))
                               hl)]
                        [(entry-enabled? e) (list fg bg)]
                        [else (list (slot-ref M 'disabled-color) bg)])])
          (for-each (lambda (line k)
                      (when (< -1 (+ row k) h)
                        (draw-line M pan (+ y0 row k) x0 w (fit-label line left w)
                                   (car colors) (cadr colors))))
                    lines (iota (length lines)))
          (loop (1+ i) (+ row (length lines))))))
    ;; The scroll markers.
    (when (and (overflows? M) (positive? h))
      (when (positive? top)
        (draw-line M pan y0 (+ x0 w) 1 "↑" fg bg))
      (when (> (lines-from M 0 w) (+ top h))
        (draw-line M pan (+ y0 h -1) (+ x0 w) 1 "↓" fg bg)))))

(define-method (widget-prepare! (M <tui-list-menu>))
  ;; The size may have changed.
  (scroll-to-current! M))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events

(define (move M dir)
  "Move up (DIR -1) or down (DIR 1) one line: through the current
entry if it runs off the view that way, otherwise to the next enabled
entry."
  (cond
   [(null? (entries M)) #f]
   [(current-runs-off? M dir) (scroll-lines! M dir)]
   [else
    (let ([i (step M dir)])
      (when i (move-to! M i)))]))

(define (handle-key M c)
  "Act on the key C.  Return #t if the menu used it."
  (let ()
    (define (go delta)
      (let ([i (step M delta)])
        (when i (move-to! M i))
        #t))
    (cond
     [(null? (entries M)) #f]
     [(eqv? c KEY_UP) (move M -1) #t]
     [(eqv? c KEY_DOWN) (move M 1) #t]
     [(eqv? c KEY_PPAGE) (go (- (page-delta M -1)))]
     [(eqv? c KEY_NPAGE) (go (page-delta M 1))]
     [(eqv? c KEY_HOME) (go (- (tui-list-menu-length M)))]
     [(eqv? c KEY_END) (go (tui-list-menu-length M))]
     [(eqv? c KEY_LEFT) (scroll-sideways! M (- (slot-ref M 'scroll-step))) #t]
     [(eqv? c KEY_RIGHT) (scroll-sideways! M (slot-ref M 'scroll-step)) #t]
     [(or (eqv? c KEY_ENTER) (eqv? c #\newline) (eqv? c #\return))
      (tui-list-menu-select! M)
      #t]
     [else #f])))

(define (handle-mouse M m)
  "Act on the mouse event M, a list (ID X Y Z BUTTONS).  Return #t if
the menu used it."
  (let ([pos (mouse-trafo (widget-panel M) (third m) (second m) #f)]
        [buttons (fifth m)])
    (and pos
         (let* ([content (widget-content-coords M)]
                [row (- (car pos) (coords-get-start-y content))]
                [col (- (cadr pos) (coords-get-start-x content))])
           ;; A click or the wheel asks for the focus; the pointer
           ;; merely passing over the menu does not.
           (when (logtest buttons (logior BUTTON1_CLICKED BUTTON1_PRESSED
                                          BUTTON4_PRESSED BUTTON5_PRESSED))
             (enqueue-symbolic-action 'focus-request M))
           (cond
            [(logtest buttons BUTTON4_PRESSED) (move M -1)]
            [(logtest buttons BUTTON5_PRESSED) (move M 1)]
            [(and (logtest buttons (logior BUTTON1_CLICKED BUTTON1_PRESSED))
                  (< -1 row (coords-get-height content))
                  (< -1 col (coords-get-width content)))
             (let ([i (entry-at-row M row)])
               (when (and i (entry-enabled? (list-ref (entries M) i)))
                 (move-to! M i)
                 (tui-list-menu-select! M)))])
           ;; A click anywhere on the menu is used up, so that widgets
           ;; underneath do not get it.
           #t))))

(define-method (widget-handle-event (M <tui-list-menu>) event)
  (cond
   [(kbd-event? event)
    (handle-key M (event-get-data event))]
   [(mouse-event? event)
    (handle-mouse M (event-get-data event))]
   [else
    (next-method)]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Description and info menus

(define-class <tui-description-menu> (<tui-list-menu>)
  (key-width #:init-keyword #:key-width #:init-value #f)
  (column-gap #:init-keyword #:column-gap #:init-value 2)
  (value-alignment #:init-keyword #:value-alignment #:init-value 'left)
  (wrap #:init-keyword #:wrap? #:init-value #f)
  ;; The width of the key column, worked out for some entries and
  ;; menu width: (ENTRIES WIDTH . KEY-COLUMN-WIDTH).
  (key-column-cache #:init-value #f))

(define (tui-description-menu? x)
  (is-a? x <tui-description-menu>))

(define (tui-description-menu-new y x height width entries . properties)
  "Create a description menu of HEIGHT lines and WIDTH columns with its
top-left corner at line Y, column X, showing ENTRIES, each a key and a
one-line value.  PROPERTIES are keywords and values, as for
tui-list-menu-new, plus #:key-width, #:column-gap, #:value-alignment
and #:wrap?."
  (let ([M (apply make <tui-description-menu>
                  #:y y #:x x #:height height #:width width
                  properties)])
    (tui-list-menu-set-entries! M entries)
    M))

(define (tui-info-menu-new y x height width entries . properties)
  "Create a description menu, as tui-description-menu-new does, that
word-wraps long values, so that an entry may take several lines."
  (apply tui-description-menu-new y x height width entries
         #:wrap? #t properties))

(define-widget-property key-width
  tui-description-menu-key-width tui-description-menu-set-key-width!)
(define-widget-property column-gap
  tui-description-menu-column-gap tui-description-menu-set-column-gap!)
(define-widget-property value-alignment
  tui-description-menu-value-alignment tui-description-menu-set-value-alignment!)
(define-widget-property wrap
  tui-description-menu-wrap? tui-description-menu-set-wrap!)

(define (key-column-width M width)
  "The width of the key column of the description menu M when it is
WIDTH columns wide."
  (or (slot-ref M 'key-width)
      (let ([cache (slot-ref M 'key-column-cache)])
        (if (and cache (eq? (car cache) (entries M)) (= (cadr cache) width))
            (cddr cache)
            (let ([kw (min (quotient width 2)
                           (fold (lambda (e acc) (max acc (string-width (entry-label e))))
                                 0 (entries M)))])
              (slot-set! M 'key-column-cache (cons* (entries M) width kw))
              kw)))))

(define (pad-to str width alignment)
  (if (eq? alignment 'right)
      (string-pad-beginning-to-width str width)
      str))

(define-method (list-menu-entry-lines (M <tui-description-menu>) e width)
  (let* ([kw (min width (key-column-width M width))]
         [gap (slot-ref M 'column-gap)]
         [vw (max 0 (- width kw gap))]
         [key (fit-label (entry-label e) 0 kw)]
         [value (or (entry-value e) "")]
         [align (slot-ref M 'value-alignment)])
    (cond
     [(zero? vw)
      (list key)]
     [(slot-ref M 'wrap)
      (let ([lines (string-render value 4 vw #f #f)]
            [indent (make-string (+ kw gap) #\space)])
        (if (null? lines)
            (list key)
            (cons (string-append key (make-string gap #\space)
                                 (pad-to (car lines) vw align))
                  (map (lambda (line) (string-append indent (pad-to line vw align)))
                       (cdr lines)))))]
     [else
      (list (string-append key (make-string gap #\space)
                           (if (<= (string-width value) vw)
                               (pad-to value vw align)
                               value)))])))
