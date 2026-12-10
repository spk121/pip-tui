(use-modules (srfi srfi-64) (pip-tui action) (pip-tui action-map) (pip-tui event))

(test-begin "action")

(define log '())
(define (record target event state)
  (set! log (cons (list target (car (event-get-data event)) state) log))
  #f)

(define A (action-new "rec" #t 'st record #f))

(test-assert "action?" (action? A))
(test-equal "name" "rec" (action-get-name A))

(action-activate A 'w1 (symbolic-event-new 'ping '()))
(test-equal "activate calls back" '((w1 ping st)) log)

(action-disable! A)
(action-activate A 'w1 (symbolic-event-new 'ping '()))
(test-equal "disabled action does nothing" 1 (length log))
(action-enable! A)

(define changed #f)
(define B (action-new "chg" #t 0 #f (lambda (s) (set! changed s))))
(action-change-state! B 5)
(test-equal "change-state" 5 (action-get-state B))
(test-equal "change-state callback" 5 changed)

;; Action maps
(set! log '())
(define amap (action-map-new '()))
(action-map-add-action! amap A 'w1)
(action-map-add-action! amap (action-new "rec" #t 'st2 record #f) 'w2)

(action-map-process-event amap (symbolic-event-new 'hello '()))
(test-equal "event reaches every entry in order"
  '((w1 hello st) (w2 hello st2)) (reverse log))

(test-equal "lookup by name" 2
  (length (action-map-lookup-action-entries-by-name amap "rec")))
(test-assert "lookup entry" (action-map-lookup-entry amap "rec" 'w2))

;; Adding a duplicate replaces the old entry.
(action-map-add-action! amap A 'w1)
(test-equal "duplicate replaced" 2
  (length (action-map-lookup-action-entries-by-name amap "rec")))

(action-map-remove-action-entries-by-target! amap 'w1)
(test-equal "remove by target" 1
  (length (action-map-lookup-action-entries-by-name amap "rec")))

(action-map-remove-action-entries-by-name! amap "rec")
(test-equal "remove by name" 0
  (length (action-map-lookup-action-entries-by-name amap "rec")))

;; Propagation: #t from a callback stops keyboard, mouse and symbolic
;; events, but idle and resize events reach every entry.
(define seen '())
(define (seer result)
  (lambda (target event state)
    (set! seen (cons target seen))
    result))
(define pmap (action-map-new '()))
(action-map-add-action! pmap (action-new "p" #t #f (seer #f) #f) 'a)
(action-map-add-action! pmap (action-new "p" #t #f (seer #t) #f) 'b)
(action-map-add-action! pmap (action-new "p" #t #f (seer #f) #f) 'c)

(set! seen '())
(test-assert "consumed event reports #t"
  (action-map-process-event pmap (kbd-event-new #\x)))
(test-equal "#t stops a kbd event" '(a b) (reverse seen))

(set! seen '())
(action-map-process-event pmap (symbolic-event-new 'ping '()))
(test-equal "#t stops a symbolic event" '(a b) (reverse seen))

(set! seen '())
(action-map-process-event pmap (idle-event-new 1.0 0.1))
(test-equal "idle events are broadcast" '(a b c) (reverse seen))

(set! seen '())
(action-map-process-event pmap (resize-event-new '()))
(test-equal "resize events are broadcast" '(a b c) (reverse seen))

(define tmap (action-map-new '()))
(action-map-add-action! tmap (action-new "p" #t #f (seer 'truthy) #f) 'a)
(action-map-add-action! tmap (action-new "p" #t #f (seer #f) #f) 'b)
(set! seen '())
(test-assert "unconsumed event reports #f"
  (not (action-map-process-event tmap (kbd-event-new #\x))))
(test-equal "only #t, not any true value, stops an event"
  '(a b) (reverse seen))

;; Keyboard focus
(define fseen '())
(define (fseer result)
  (lambda (target event state)
    (set! fseen (cons (cons target (let ([d (event-get-data event)])
                                     (if (pair? d) (car d) d)))
                      fseen))
    result))
(define fmap (action-map-new '()))
(for-each (lambda (t)
            (action-map-add-action! fmap (action-new "k" #t #f (fseer #f) #f) t))
          '(w1 w2 bar))
(action-map-add-focusable! fmap 'w1)
(action-map-add-focusable! fmap 'w2)
(test-eq "first focusable gets the focus" 'w1 (action-map-get-focus fmap))

(set! fseen '())
(action-map-process-event fmap (kbd-event-new #\x))
(test-equal "keys go to the focused target, then to non-focusable ones"
  '((w1 . #\x) (bar . #\x)) (reverse fseen))

(set! fseen '())
(test-assert "Tab is consumed" (action-map-process-event fmap (kbd-event-new #\tab)))
(test-eq "Tab moves the focus" 'w2 (action-map-get-focus fmap))
(test-equal "Tab is offered to the focused target, then focus-out and focus-in go to all"
  '((w1 . #\tab) (w1 . focus-out) (w2 . focus-out) (bar . focus-out)
    (w1 . focus-in) (w2 . focus-in) (bar . focus-in))
  (reverse fseen))

(action-map-focus-next! fmap)
(test-eq "focus wraps around" 'w1 (action-map-get-focus fmap))
(action-map-focus-prev! fmap)
(test-eq "focus-prev wraps around" 'w2 (action-map-get-focus fmap))

;; A focused target that consumes Tab keeps the focus.
(action-map-add-action! fmap (action-new "k" #t #f (fseer #t) #f) 'w2)
(action-map-process-event fmap (kbd-event-new #\tab))
(test-eq "consumed Tab does not move the focus" 'w2 (action-map-get-focus fmap))

(test-eq "focusable?" #t (action-map-focusable? fmap 'w1))
(test-eq "not focusable?" #f (action-map-focusable? fmap 'bar))

(action-map-set-focus! fmap 'w1)
(test-eq "set-focus!" 'w1 (action-map-get-focus fmap))
(test-error "set-focus! rejects a non-focusable target"
  #t (action-map-set-focus! fmap 'bar))

(action-map-remove-action-entries-by-target! fmap 'w1)
(test-eq "removing the focused target moves the focus" 'w2
  (action-map-get-focus fmap))
(action-map-remove-focusable! fmap 'w2)
(test-eq "no focusable targets, no focus" #f (action-map-get-focus fmap))

(set! fseen '())
(action-map-process-event fmap (kbd-event-new #\tab))
;; Re-adding w2's action moved it after bar.
(test-equal "with no focusables, Tab is an ordinary key"
  '((bar . #\tab) (w2 . #\tab)) (reverse fseen))

;; Events
(test-assert "kbd-event?" (kbd-event? (kbd-event-new #\a)))
(test-assert "idle-event?" (idle-event? (idle-event-new 1.0 0.1)))
(test-equal "symbolic data" '(foo . 1) (event-get-data (symbolic-event-new 'foo 1)))

;; Events and actions check their arguments; event predicates are #f
;; for what is not an event.
(test-equal "an event predicate is #f for a non-event" '(#f #f #f)
  (list (kbd-event? 'x) (idle-event? 42) (symbolic-event? "s")))
(test-assert "and #t for its own kind" (kbd-event? (kbd-event-new #\a)))
(test-error "a key event's key is a character or a key code" #t (kbd-event-new "a"))
(test-error "a symbolic event's name is a symbol" #t (symbolic-event-new "ping" '()))
(test-error "an idle event's delta is not negative" #t (idle-event-new 10 -1))
(test-error "an action's name is a string" #t (action-new 'a #t #f #f #f))
(test-error "its enabled flag a boolean" #t (action-new "a" 'yes #f #f #f))
(test-error "its callbacks procedures or #f" #t (action-new "a" #t #f 'cb #f))

(test-error "an action map holds (action . target) pairs" #t (action-map-new '(1 2)))

(test-end "action")
