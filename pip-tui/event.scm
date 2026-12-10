(define-module (pip-tui event)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (pip-tui typecheck)
  #:export (event-get-data
	    assert-event
	    kbd-event-new
	    kbd-event?
	    mouse-event-new
	    mouse-event?
	    signal-event-new
	    signal-event?
	    resize-event-new
	    resize-event?
	    symbolic-event-new
	    symbolic-event?
	    idle-event-new
	    idle-event?))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; EVENT
;; An event is a simple class that represents some action
;; that occurs in the main loop.

;; The event types are
;; 1. keyboard events
;; 2. mouse events
;; 3. POSIX signals (unimplemented)
;; 4. terminal resize events, SIGWINCH (unimplemented)
;; 5. symbolic -- a scheme symbol pushed onto the main loop
;; 6. idle -- a timestamp event fired automatically when idle
;; These are fired by the main loop

(define-record-type <event>
  (event-new type
	     data)
  event?
  (type event-get-type event-set-type!)
  (data event-get-data event-set-data!))

(define-syntax assert-event
  (syntax-rules ()
    ((_ val)
     (typecheck val 'event event?))))

(define-syntax assert-mevent
  (syntax-rules ()
    ((_ val)
     ;; (ncurses curses) is referenced lazily so that this module can
     ;; be loaded, e.g. by unit tests, without guile-ncurses.
     (typecheck val 'mevent (@ (ncurses curses) mevent?)))))

(define (kbd-event-new key-or-char)
  "An event for KEY-OR-CHAR: a character, or an exact integer key code."
  (check-type "kbd-event-new" (lambda (k) (or (char? k) (exact-integer? k)))
              key-or-char "a character or an exact integer key code")
  (event-new 'kbd key-or-char))

;; Each predicate is #f for what is not an event.
(define (event-of-type? x type)
  (and (event? x) (eq? (event-get-type x) type)))

(define (kbd-event? x)
  (event-of-type? x 'kbd))

(define (mouse-event-new mevent)
  (assert-mevent mevent)
  (event-new 'mouse mevent))

(define (mouse-event? x)
  (event-of-type? x 'mouse))

(define (signal-event-new posix-signal-id)
  (check-type "signal-event-new" exact-positive-integer? posix-signal-id
              "a signal number")
  (event-new 'signal posix-signal-id))

(define (signal-event? x)
  (event-of-type? x 'signal))

(define (resize-event-new x)
  (event-new 'resize x))

(define (resize-event? x)
  (event-of-type? x 'resize))

(define (symbolic-event-new sym data)
  (check-type "symbolic-event-new" symbol? sym "a symbol")
  (event-new 'symbolic (cons sym data)))

(define (symbolic-event? x)
  (event-of-type? x 'symbolic))

(define (idle-event-new time-cur delta-time)
  (check-type "idle-event-new" real? time-cur "a time, a real number")
  (check-type "idle-event-new" non-negative-real? delta-time
              "a time since the last, a real number 0 or more")
  (event-new 'idle (cons time-cur delta-time)))

(define (idle-event? x)
  (event-of-type? x 'idle))
