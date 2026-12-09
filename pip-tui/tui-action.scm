(define-module (pip-tui tui-action)
  #:use-module (ice-9 optargs)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ncurses curses)
  #:use-module (ncurses panel)
  #:use-module (pip-tui typecheck)
  #:use-module (pip-tui pip-color-names)
  #:use-module (pip-tui time)
  ;;#:use-module (pip-tui action)
  #:use-module (pip-tui action-map)
  #:use-module (pip-tui event)
  #:export (
	    main-loop
	    enqueue-symbolic-action
	    ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MAIN EVENT LOOP

;; The main event loop gets events such as keypresses and mouse events
;; and passes them to the action map.  "Symbolic actions" can be
;; placed on the queue.  Idle events are sent IDLES_PER_SECOND times a
;; second, even while input keeps arriving, to drive animation and
;; audio.  Between events the loop waits in getch, so it uses no CPU
;; while nothing happens.  The screen is repainted at most
;; FRAMES_PER_SECOND times a second.

;; Symbolic actions that the main loop handles itself:
;;   main-loop-break           stop the loop
;;   (focus-request . WIDGET)  give WIDGET the keyboard focus, if it is
;;                             focusable; widgets send this when clicked
;;   (main-loop-detach . T)    remove the actions of target T

;; PulseAudio asks for 100 ms of latency, so 100 idle events a second
;; keep its buffers well fed.
(define IDLES_PER_SECOND 100)
(define FRAMES_PER_SECOND 60)

(define *symbolic-actions* '())

(define (enqueue-symbolic-action sym data)
  (assert-symbol sym)
  (set! *symbolic-actions*
    (append! *symbolic-actions* (list (cons sym data)))))

(define (dequeue-symbolic-action)
  (if (null-list? *symbolic-actions*)
      #f
      (begin
	(let ([ret (car *symbolic-actions*)])
	  (set! *symbolic-actions* (cdr *symbolic-actions*))
	  ret))))

(define (wait-for-input seconds)
  "Wait up to SECONDS for a key, mouse or resize event on the standard
screen and return it, or return #f if none arrived."
  (timeout! (stdscr) (max 0 (inexact->exact (ceiling (* 1000 seconds)))))
  (let ([c (getch (stdscr))])
    (cond
     [(eqv? c KEY_RESIZE) (resize-event-new '())]
     [(eqv? c KEY_MOUSE)  (mouse-event-new (getmouse))]
     [(or (char? c) (integer? c)) (kbd-event-new c)]
     [else #f])))

(define (main-loop amap)
  "Process events using the event handlers in the action map AMAP.
Loop continuously until the break signal is received or until some add
a 'main-loop-break signal to the queue."
  (let ([running #t]
	[verbose #f]
	[last-idle-time (now)]
	[last-draw-time (now)]
	[idle-duration (/ 1.0 IDLES_PER_SECOND)])

    (define (handle! evt)
      (when verbose
	(move (stdscr) 0 0)
	(addstr (stdscr) (format #f "~s: ~s     " (now) evt))
	(refresh (stdscr)))
      (cond
       ;; Certain symbolic actions are process by the main loop
       [(and (symbolic-event? evt) (eq? 'main-loop-break (car (event-get-data evt))))
	(set! running #f)]
       [(and (symbolic-event? evt) (eq? 'main-loop-verbose (car (event-get-data evt))))
	(set! verbose #t)]
       [(and (symbolic-event? evt) (eq? 'main-loop-quiet (car (event-get-data evt))))
	(set! verbose #f)]
       [(and (symbolic-event? evt) (eq? 'main-loop-slow (car (event-get-data evt))))
	(set! idle-duration 1.0)]
       [(and (symbolic-event? evt) (eq? 'main-loop-default (car (event-get-data evt))))
	(set! idle-duration (/ 1.0 IDLES_PER_SECOND))]
       [(and (symbolic-event? evt) (eq? 'main-loop-fast (car (event-get-data evt))))
	(set! idle-duration 0.0)]

       [(and (symbolic-event? evt) (eq? 'main-loop-detach (car (event-get-data evt))))
	(action-map-remove-action-entries-by-target! amap (cdr (event-get-data evt)))]

       ;; A widget that was clicked asks for the keyboard focus.  It
       ;; gets it only if it is focusable.
       [(and (symbolic-event? evt) (eq? 'focus-request (car (event-get-data evt))))
	(let ([target (cdr (event-get-data evt))])
	  (when (action-map-focusable? amap target)
	    (action-map-set-focus! amap target)))]

       [else
	(action-map-process-event amap evt)]))

    (while running
      ;; Each pass handles a queued symbolic action if there is one;
      ;; otherwise it waits for input until the next idle event is due,
      ;; or only polls if that is already due.  Then, if an idle event
      ;; is due, it sends one.  So neither input nor idle events can
      ;; starve the other, even with main-loop-fast or slow handlers.
      (let ([sym (dequeue-symbolic-action)])
	(if sym
	    (handle! (symbolic-event-new (car sym) (cdr sym)))
	    (let ([evt (wait-for-input
			(- (+ last-idle-time idle-duration) (now)))])
	      (when evt
		(handle! evt)))))

      (let ([time-cur (now)])
	(when (and running
		   (>= time-cur (+ last-idle-time idle-duration)))
	  (handle! (idle-event-new time-cur (- time-cur last-idle-time)))
	  (set! last-idle-time time-cur)))

      (let ([time-cur (now)])
	(when (>= time-cur (+ last-draw-time (/ 1.0 FRAMES_PER_SECOND)))
	  (update-panels)
	  (doupdate)
	  (set! last-draw-time time-cur))))))
