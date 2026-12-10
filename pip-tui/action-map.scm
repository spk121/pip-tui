(define-module (pip-tui action-map)
  #:use-module (ice-9 optargs)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (pip-tui typecheck)
  #:use-module (pip-tui action)
  #:use-module (pip-tui event)
  #:export (;; action-entry?
            ;; assert-action-entry
            ;; action-entry-name=?

            action-map-new
            action-map?
            assert-action-map

            action-map-lookup-entry
            action-map-lookup-action-entries-by-name
            action-map-remove-action-entries-by-name!
            action-map-remove-action-entries-by-target!
            action-map-add-action!
            action-map-add-action-first!
            action-map-change-action-entry-state!
            action-map-enable-action-entry!
            action-map-disable-action-entry!
            action-map-process-event

            action-map-add-focusable!
            action-map-focusable?
            action-map-remove-focusable!
            action-map-get-focus
            action-map-set-focus!
            action-map-focus-next!
            action-map-focus-prev!
            ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ACTION ENTRY

;; An action entry is an entry in the action map.  It is a
;; pair that associates an <action> with a TUI widget target.

(define (action-entry? x)
  (and (pair? x)
       (action? (car x))))

(define-syntax assert-action-entry
  (syntax-rules ()
    ((_ val)
     (typecheck val 'action-entry action-entry?))))

(define (action-entry=? E1 E2)
  (assert-action-entry E1)
  (assert-action-entry E2)
  (and (equal? (car E1) (car E2))
       (equal? (cdr E1) (cdr E2))))

(define (action-entry-name=? entry name)
  (string=? name (action-get-name (car entry))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ACTION MAP

;; An <action-map> is just a container for a list of action entries,
;; that is, a list of pairs of <action>s and targets.
;; The important method is process-event, which passes an event to
;; each of the actions to see if the action will process it.

;; process-event is at the heart of the main loop

;; An action map also holds keyboard focus.  FOCUSABLES is the list of
;; targets that take part in focus, in Tab order, and FOCUS is the one
;; that has it, or #f.

(define-record-type <action-map>
  (%make-action-map entries focusables focus)
  action-map?
  (entries get-entries set-entries!)
  (focusables get-focusables set-focusables!)
  (focus get-focus set-focus!))

(define (action-map-new entries)
  "Make an action map holding ENTRIES, a list of (ACTION . TARGET)
pairs, with no focusable targets."
  (check-type "action-map-new" (lambda (l) (and (list? l) (every action-entry? l)))
              entries "a list of (ACTION . TARGET) pairs")
  (%make-action-map entries '() #f))

(define-syntax assert-action-map
  (syntax-rules ()
    ((_ val)
     (typecheck val 'action-map action-map?))))

(define (action-map-lookup-entry amap name target)
  "Given an action map AMAP, the name of an action NAME (a string),
and a the target of an action TARGET, this returns a pair (ACTION
. TARGET), or #f it the action/target pair was not found."
  (assert-action-map amap)
  (assert-string name)
  (find (lambda (entry)
          (and (string=? (action-get-name (car entry)) name)
               (equal? (cdr entry) target)))
        (get-entries amap)))

(define (action-map-lookup-action-entries-by-name amap name)
  "This searches an action map AMAP for all actions with the name NAME (a string).
It returns and empty list of no actions with that name were found."
  (assert-action-map amap)
  (assert-string name)
  (filter (lambda (entry)
            (action-entry-name=? entry name))
          (get-entries amap)))

(define (action-map-remove-action-entry! amap name target)
  "This searches an action map AMAP for an action with the given NAME
and TARGET and removes it, if it exists."
  (assert-action-map amap)
  (assert-string name)
  (set-entries! amap
                (filter (lambda (E)
                          (or (not (string=? (action-get-name (car E)) name))
                              (not (equal? target (cdr E)))))
                        (get-entries amap))))

(define (action-map-remove-action-entries-by-name! amap name)
  "This searches an action map AMAP for all actions with the given
NAME and removes them."
  (assert-action-map amap)
  (assert-string name)
  (set-entries! amap
                (filter (lambda (entry)
                          (not (action-entry-name=? entry name)))
                        (get-entries amap))))

(define (action-entry-get-target AE)
  (assert-action-entry AE)
  (cdr AE))

(define (action-map-remove-action-entries-by-target! amap target)
  "This searches an action map AMAP for all actions with the given
TARGET and removes them.  The target also stops being focusable."
  (assert-action-map amap)
  (action-map-remove-focusable! amap target)
  (set-entries! amap
                (filter (lambda (entry)
                          (not (equal? target (cdr entry))))
                        (get-entries amap))))

(define (action-map-add-action! amap action target)
  "This adds a given <action> with its associated TARGET to an action
map AMAP."
  (assert-action-map amap)
  (assert-action action)
  ;; If this entry is duplicate, erase remove the original instance of
  ;; this action entry in the action map, so that this new instance
  ;; may be placed at the back of the list.
  (action-map-remove-action-entry! amap (action-get-name action) target)
  (set-entries! amap
                (append! (get-entries amap)
                         (list (cons action target)))))

(define (action-map-add-action-first! amap action target)
  "Add ACTION with its TARGET to the action map AMAP, before every other
action, so that it sees mouse and symbolic events first.  A modal
dialog uses this to take the mouse."
  (assert-action-map amap)
  (assert-action action)
  (action-map-remove-action-entry! amap (action-get-name action) target)
  (set-entries! amap (cons (cons action target) (get-entries amap))))

(define (action-map-change-action-entry-state! amap name target state)
  "This searches an action map AMAP for an action with the given NAME
and TARGET.  If found, and if the action is active, it sets its STATE."
  (assert-action-map amap)
  (assert-string name)
  (let ((AE (action-map-lookup-entry amap name target)))
    (when AE
          (action-change-state! (car AE) state))))

(define (action-map-enable-action-entry! amap name target)
  "This searches an action map AMAP for an action with the given NAME
and TARGET.  If found, and if the action set active."
  (assert-action-map amap)
  (assert-string name)
  (let ((AE (action-map-lookup-entry amap name target)))
    (when AE
          (action-enable! (car AE)))))

(define (action-map-disable-action-entry! amap name target)
  "This searches an action map AMAP for an action with the given NAME
and TARGET.  If found, and if the action is set inactive."
  (assert-action-map amap)
  (assert-string name)
  (let ((AE (action-map-lookup-entry amap name target)))
    (when AE
          (action-disable! (car AE)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; KEYBOARD FOCUS

;; Keyboard events go first to the actions of the focused target.  If
;; none of them consumes the event, Tab and Shift-Tab move the focus,
;; and anything else goes on to the actions of targets that are not
;; focusable, such as a menubar's hotkeys.  Focusable targets without
;; the focus get no keyboard events.

;; When the focus moves, the old target is sent the symbolic event
;; (focus-out . TARGET) and the new one (focus-in . TARGET).

(define (action-map-get-focus amap)
  "Return the target that has the keyboard focus in AMAP, or #f."
  (assert-action-map amap)
  (get-focus amap))

(define (focusable? amap target)
  (memq target (get-focusables amap)))

(define (action-map-focusable? amap target)
  "Return #t if TARGET was added to the action map AMAP with
action-map-add-focusable!."
  (assert-action-map amap)
  (and (focusable? amap target) #t))

(define (action-map-set-focus! amap target)
  "Give the keyboard focus to TARGET, which must have been added with
action-map-add-focusable!, or remove the focus if TARGET is #f."
  (assert-action-map amap)
  (unless (or (not target) (focusable? amap target))
    (scm-error 'misc-error "action-map-set-focus!"
               "target is not focusable: ~s" (list target) #f))
  (let ([old (get-focus amap)])
    (unless (eq? old target)
      (set-focus! amap target)
      (when old
        (action-map-process-event amap (symbolic-event-new 'focus-out old)))
      (when target
        (action-map-process-event amap (symbolic-event-new 'focus-in target))))))

(define (action-map-add-focusable! amap target)
  "Make TARGET take part in keyboard focus, after the targets already
added.  The first focusable target gets the focus."
  (assert-action-map amap)
  (unless (focusable? amap target)
    (set-focusables! amap (append (get-focusables amap) (list target)))
    (unless (get-focus amap)
      (action-map-set-focus! amap target))))

(define (neighbour lst x step)
  "Return the element STEP places after X in the circular list LST.  If
X is not in LST, a forward step gives the first element and a backward
step the last."
  (let ([i (list-index (lambda (y) (eq? x y)) lst)]
        [n (length lst)])
    (list-ref lst (modulo (if i
                              (+ i step)
                              (if (> step 0) (1- step) step))
                          n))))

(define (action-map-remove-focusable! amap target)
  "Stop TARGET taking part in keyboard focus.  If it had the focus, the
focus moves to the next focusable target, if any."
  (assert-action-map amap)
  (when (focusable? amap target)
    (let ([next (and (eq? target (get-focus amap))
                     (> (length (get-focusables amap)) 1)
                     (neighbour (get-focusables amap) target 1))])
      (when (eq? target (get-focus amap))
        (action-map-set-focus! amap next))
      (set-focusables! amap (delete target (get-focusables amap) eq?)))))

(define (move-focus! amap step)
  (let ([lst (get-focusables amap)])
    (unless (null? lst)
      (action-map-set-focus! amap (neighbour lst (get-focus amap) step)))))

(define (action-map-focus-next! amap)
  "Move the keyboard focus to the next focusable target, wrapping
around."
  (assert-action-map amap)
  (move-focus! amap 1))

(define (action-map-focus-prev! amap)
  "Move the keyboard focus to the previous focusable target, wrapping
around."
  (assert-action-map amap)
  (move-focus! amap -1))

(define (back-tab-key? c)
  ;; KEY_BTAB is looked up lazily, so that this module loads without
  ;; guile-ncurses.  Only integer keys can be KEY_BTAB.
  (and (integer? c)
       (eqv? c (@ (ncurses curses) KEY_BTAB))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; DISPATCH

(define (activate-entries entries event broadcast)
  "Activate the actions of ENTRIES in order.  Unless BROADCAST, stop at
the first one that returns #t.  Returns #t if one did."
  (let loop ([entries entries] [consumed #f])
    (cond
     [(null? entries) consumed]
     [(eq? #t (action-activate (caar entries)  ; action
                               (cdar entries)  ; target
                               event))
      (if broadcast
          (loop (cdr entries) #t)
          #t)]
     [else
      (loop (cdr entries) consumed)])))

(define (process-kbd-event amap event entries)
  (let ([focus (get-focus amap)]
        [c (event-get-data event)])
    (or (and focus
             (activate-entries (filter (lambda (e) (eq? (cdr e) focus))
                                       entries)
                               event #f))
        (and (pair? (get-focusables amap))
             (cond
              [(eqv? c #\tab) (action-map-focus-next! amap) #t]
              [(back-tab-key? c) (action-map-focus-prev! amap) #t]
              [else #f]))
        (activate-entries (filter (lambda (e)
                                    (not (focusable? amap (cdr e))))
                                  entries)
                          event #f))))

(define (broadcast-event? event)
  "Idle and resize events go to every entry: each widget needs them to
animate or re-lay itself out, whatever another widget did with them."
  (or (idle-event? event)
      (resize-event? event)))

(define (action-map-process-event amap event)
  "Send EVENT to the actions in the action map AMAP, in the order they
were added.  Keyboard, mouse and symbolic events stop at the first
action whose callback returns #t; idle and resize events always reach
every action.  Keyboard events are routed by focus, as described
above.  Returns #t if an action consumed the event."
  (assert-action-map amap)
  (assert-event event)
  ;; Work on a copy of the entries, so that an action that adds or
  ;; removes entries does not disturb this pass.
  (let ([entries (list-copy (get-entries amap))])
    (if (kbd-event? event)
        (process-kbd-event amap event entries)
        (activate-entries entries event (broadcast-event? event)))))
