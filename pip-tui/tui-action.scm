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
	    input-hook
	    run-input-hook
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

;; INPUT HOOK

;; input-hook is run with each thing the user does: a key, as getch
;; returns it, a character or a key code such as KEY_UP, or a mouse
;; button press or click, as getmouse returns it, a list (ID X Y Z
;; BUTTON-STATE).  Mouse movements and button releases do not run it,
;; nor does a resize.  The main loop runs it before handling the
;; event, and tui-form-run for each key the form reads.  It is how
;; (pip-tui audio)'s keyclick-attach! makes keys click:
;;
;;   (add-hook! input-hook (lambda (input) ...))

(define input-hook (make-hook 1))

(define BUTTON_PRESSES
  (logior BUTTON1_PRESSED BUTTON1_CLICKED BUTTON1_DOUBLE_CLICKED BUTTON1_TRIPLE_CLICKED
          BUTTON2_PRESSED BUTTON2_CLICKED BUTTON2_DOUBLE_CLICKED BUTTON2_TRIPLE_CLICKED
          BUTTON3_PRESSED BUTTON3_CLICKED BUTTON3_DOUBLE_CLICKED BUTTON3_TRIPLE_CLICKED
          BUTTON4_PRESSED BUTTON4_CLICKED BUTTON4_DOUBLE_CLICKED BUTTON4_TRIPLE_CLICKED
          BUTTON5_PRESSED BUTTON5_CLICKED BUTTON5_DOUBLE_CLICKED BUTTON5_TRIPLE_CLICKED))

(define (run-input-hook input)
  "Run input-hook with INPUT, a key or a mouse event as getch and
getmouse return them, if it is something the user did on purpose: any
key but KEY_RESIZE and KEY_MOUSE, or a mouse event with a button press
or click in it."
  (when (cond
         [(char? input) #t]
         [(integer? input) (not (memv input (list KEY_RESIZE KEY_MOUSE)))]
         [(and (list? input) (= (length input) 5) (integer? (list-ref input 4)))
          (not (zero? (logand (list-ref input 4) BUTTON_PRESSES)))]
         [else #f])
    (run-hook input-hook input)))

(define (wait-for-input seconds)
  "Wait up to SECONDS for a key, mouse or resize event on the standard
screen and return it, or return #f if none arrived."
  (timeout! (stdscr) (max 0 (inexact->exact (ceiling (* 1000 seconds)))))
  (let ([c (getch (stdscr))])
    (cond
     [(eqv? c KEY_RESIZE) (resize-event-new '())]
     ;; getmouse gives #f for a mouse report ncurses could not read.
     [(eqv? c KEY_MOUSE)
      (let ([m (getmouse)])
        (and m
             (begin
               (run-input-hook m)
               (mouse-event-new m))))]
     [(or (char? c) (integer? c))
      (run-input-hook c)
      (kbd-event-new c)]
     [else #f])))

(define (main-loop amap)
  "Process events using the event handlers in the action map AMAP.
Loop continuously until the break signal is received or until some add
a 'main-loop-break signal to the queue."
  (assert-action-map amap)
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
