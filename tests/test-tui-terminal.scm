;;; Tests of (pip-tui tui-terminal).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui pip-color-names)
             (pip-tui time)
             (pip-tui event)
             (pip-tui tui-widget)
             (pip-tui tui-typewriter)
             (pip-tui tui-terminal))

(test-begin "tui-terminal")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

(define text "Choose one.\n[First link]\n[Second link]")

;; The terminal reveals 74 characters a second.
(define cps 74)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Revealing the text

(with-test-screen (10 30)
  (let ([t (tui-terminal-new 0 0 4 20 text #:draw-start-time (+ (now) 100))])
    (test-equal "before the start time, nothing shows"
      '("" "" "" "") (region 0 0 4 20))
    (press t #\newline)
    (test-equal "Enter reveals all the text at once"
      '("Choose one." "[First link]" "[Second link]" "") (region 0 0 4 20))))

(with-test-screen (10 30)
  ;; A clock that moves only when the test says, so that how much is
  ;; revealed does not depend on how fast the test runs.
  (let* ([time 1000.0]
         [advance! (lambda (seconds) (set! time (+ time seconds)))])
    (parameterize ([current-clock (lambda () time)])
      ;; Started long enough ago for 8 characters.
      (let ([t (tui-terminal-new 0 0 4 20 text
                                 #:draw-start-time (- time (/ 8.4 cps)))])
        (test-equal "part of the text shows, at 74 characters a second"
          "Choose o" (car (region 0 0 1 20)))
        (test-equal "the rest is still hidden" "" (cadr (region 0 0 2 20)))
        (let ([heard '()])
          (define (note! w str) (set! heard (cons str heard)))
          (add-hook! typewriter-hook note!)
          (widget-handle-event t (idle-event-new (now) 0))
          (test-equal "an idle event with no time passed types nothing more"
            "Choose o" (car (region 0 0 1 20)))
          (test-equal "and makes no sound" '() heard)
          ;; "ne.", the line end and "[First": 10 characters.
          (widget-handle-event t (idle-event-new (now) (/ 10.5 cps)))
          (test-equal "idle events type more, at its rate"
            '("Choose one." "[First" "") (region 0 0 3 20))
          (test-equal "running typewriter-hook with the characters typed"
            '("ne.[First") heard)
          (remove-hook! typewriter-hook note!))))))

(with-test-screen (10 30)
  (let* ([sounds 0]
         [note! (lambda args (set! sounds (1+ sounds)))]
         [t (begin
              (add-hook! typewriter-start-hook note!)
              (add-hook! typewriter-hook note!)
              (tui-terminal-new 0 0 4 20 text #:draw-start-time 0))])
    (remove-hook! typewriter-start-hook note!)
    (remove-hook! typewriter-hook note!)
    (test-equal "catching up with a start time long ago makes no sound" 0 sounds)
    (test-equal "a start time long ago shows all the text"
      '("Choose one." "[First link]" "[Second link]" "") (region 0 0 4 20))
    (test-assert "and says it is done"
      (memq 'typewriter-done (map car (take-symbolic-actions!))))))

(with-test-screen (10 30)
  (let ([t (tui-terminal-new 0 0 2 20 (lambda () "From a procedure")
                             #:draw-start-time 0)])
    (test-equal "the text can be a procedure that returns it"
      '("From a procedure" "") (region 0 0 2 20))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Choosing a link

(with-test-screen (10 30)
  (let* ([chosen '()]
         [t (tui-terminal-new 0 0 4 20 text #:draw-start-time 0
                              #:completion-cb
                              (lambda (t)
                                (set! chosen (cons (tui-terminal-hotspot-cur t) chosen))))]
         [fg (widget-text-color t)]
         [bg (widget-bg-color t)])
    (test-equal "the first link is selected" 0 (tui-terminal-hotspot-cur t))
    (test-equal "and drawn in reverse"
      (list (list bg fg) (list fg bg))
      (list (screen-colors 1 0) (screen-colors 2 0)))
    (test-equal "the plain text is not" (list fg bg) (screen-colors 0 0))
    (test-equal "Down is used" #t (press t KEY_DOWN))
    (test-equal "Down selects the next link" 1 (tui-terminal-hotspot-cur t))
    (test-equal "which is drawn in reverse"
      (list (list fg bg) (list bg fg))
      (list (screen-colors 1 0) (screen-colors 2 0)))
    (press t KEY_DOWN)
    (test-equal "Down stops at the last link" 1 (tui-terminal-hotspot-cur t))
    (press t KEY_UP KEY_UP)
    (test-equal "Up stops at the first" 0 (tui-terminal-hotspot-cur t))
    (press t #\newline)
    (test-equal "Enter calls the completion procedure" '(0) chosen)
    (test-equal "other keys are not used" #f (press t #\x))))

(with-test-screen (12 30)
  (let* ([chosen #f]
         [t (tui-terminal-new 2 4 9 24
                              "Choose a link from this list of links below.\n[A long link that wraps over more than one line]\n[Second]"
                              #:border-type 'border-light #:horizontal-padding 1
                              #:draw-start-time 0
                              #:completion-cb
                              (lambda (t) (set! chosen (tui-terminal-hotspot-cur t))))])
    (let ([pos (screen-find "Second")])
      (click t (car pos) (cadr pos))
      (test-equal "clicking a link chooses it" 1 chosen))
    ;; The long link wraps; its middle line is on screen line 7.
    (set! chosen #f)
    (click t 7 6)
    (test-equal "clicking the middle of a wrapped link chooses it" 0 chosen)
    (set! chosen #f)
    (click t 7 4)
    (click t 7 5)
    (click t 7 26)
    (click t 7 27)
    (test-equal "clicking the border or padding beside it does not" #f chosen)
    (test-equal "a click outside the terminal is not used" #f (click t 0 0))))

(with-test-screen (10 30)
  (let ([t (tui-terminal-new 0 0 4 20 text #:draw-start-time (+ (now) 100))])
    (click t 1 1)
    (test-equal "a click while drawing reveals all the text"
      '("Choose one." "[First link]" "[Second link]" "") (region 0 0 4 20))))

(with-test-screen (10 30)
  (let ([t (tui-terminal-new 0 0 2 20 "One\nTwo\n[Below the bottom]"
                             #:draw-start-time 0)])
    (test-equal "a link below the bottom is scrolled to"
      '("Two" "[Below the bottom]") (region 0 0 2 20))
    (test-equal "and nothing is drawn under the terminal" "" (car (region 2 0 1 20)))))

(with-test-screen (10 30)
  (let* ([chosen #f]
         [t (tui-terminal-new 0 0 3 20 "[Top]\nOne\nTwo\nThree\n[Bottom]"
                              #:draw-start-time 0
                              #:completion-cb
                              (lambda (t) (set! chosen (tui-terminal-hotspot-cur t))))]
         [fg (widget-text-color t)])
    (test-equal "when all is typed, it scrolls back to the first link"
      '("[Top]" "One" "Two") (region 0 0 3 20))
    (press t KEY_DOWN)
    (test-equal "Down scrolls to show the next"
      '("Two" "Three" "[Bottom]") (region 0 0 3 20))
    (test-equal "drawn in reverse where it now is" fg (cadr (screen-colors 2 0)))
    (press t KEY_UP)
    (test-equal "Up scrolls back" "[Top]" (car (region 0 0 1 20)))
    (press t KEY_DOWN)
    (click t 2 2)
    (test-equal "a click on a link of the scrolled text chooses it" 1 chosen)))

(with-test-screen (10 30)
  (let ([t (tui-terminal-new 0 0 3 20 "One two" #:draw-start-time (+ (now) 100))])
    (widget-handle-event t (idle-event-new (now) 1))
    (test-equal "nothing is typed before the start time" "" (car (region 0 0 1 20)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Properties

(with-test-screen (10 30)
  (let* ([chosen #f]
         [t (tui-terminal-new 0 0 4 24 "One two three [Link]"
                              #:border-type 'border-light #:draw-start-time 0
                              #:completion-cb (lambda (t) (set! chosen #t)))])
    (test-equal "fits on one line" "│One two three [Link]  │" (cadr (region 0 0 2 24)))
    (widget-set-horizontal-padding! t 4)
    (test-equal "more padding re-wraps the text"
      '("│    One two three     │" "│    [Link]            │")
      (region 1 0 2 24))
    (let ([pos (screen-find "Link")])
      (click t (car pos) (cadr pos))
      (test-equal "and the link moved with it" #t chosen))
    (widget-set-text-color! t COLOR_INDEX_PIPGREEN2)
    (test-equal "the text colour property" COLOR_INDEX_PIPGREEN2
      (car (screen-colors 1 5)))))

(with-test-screen (12 40)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))])
    (test-equal "a terminal's state is drawing or control" 'wrong-type-arg
      (key (lambda () (tui-terminal-new 0 0 5 20 "hi" #:state 'controll))))
    (let ([tt (tui-terminal-new 0 0 5 20 "hi")])
      (test-equal "its completion callback is a procedure" 'wrong-type-arg
        (key (lambda () (tui-terminal-set-completion-cb! tt "done")))))))

(test-end "tui-terminal")
