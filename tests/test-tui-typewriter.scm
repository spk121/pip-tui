;;; Tests of (pip-tui tui-typewriter): text wrapped first, then typed a
;;; character at a time on idle events, with a hook for each step that
;;; types graphic characters.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui event)
             (pip-tui tui-widget)
             (pip-tui tui-typewriter))

(test-begin "tui-typewriter")

(define (tw-idle w seconds)
  ;; An idle event SECONDS after the last.
  (widget-handle-event w (idle-event-new 0 seconds)))

(define tw-heard '())
(define (tw-note! w str) (set! tw-heard (cons str tw-heard)))
(add-hook! typewriter-hook tw-note!)

(define (tw-done-actions)
  (filter (lambda (a) (eq? (car a) 'typewriter-done)) (take-symbolic-actions!)))

;; 3 lines of 12 columns, so that this wraps as
;; "Welcome to" / "PIPCO" / "Industries".
(define tw-text "Welcome to PIPCO Industries")

(with-test-screen (6 20)
  (take-symbolic-actions!)
  (let ([w (tui-typewriter-new 1 2 3 12 #:text tw-text)])
    (test-equal "nothing is shown before it types" "" (string-trim-right (screen-line 1)))
    (test-assert "and it is not done" (not (tui-typewriter-done? w)))

    (set! tw-heard '())
    (tui-typewriter-advance! w 3)
    (test-equal "it types a character at a time" "  Wel" (string-trim-right (screen-line 1)))
    (test-equal "running the hook with what it typed" '("Wel") tw-heard)

    (tui-typewriter-advance! w 6)
    (test-equal "a word is typed where it will end up, not on the line it starts"
      "  Welcome t" (string-trim-right (screen-line 1)))
    (test-equal "and the next line is empty until it gets there" ""
      (string-trim-right (screen-line 2)))

    (set! tw-heard '())
    (tui-typewriter-advance! w 2)
    (test-equal "the end of a line is a step of its own" ""
      (string-trim-right (screen-line 2)))
    (test-equal "a space and a line end make no sound, but o does" '("o") tw-heard)
    (set! tw-heard '())
    (tui-typewriter-advance! w 1)
    (test-equal "then the next line starts" "  P" (string-trim-right (screen-line 2)))

    (test-assert "no done before the end" (null? (tw-done-actions)))
    (tui-typewriter-advance! w 100)
    (test-equal "it stops at the end"
      '("  Welcome to" "  PIPCO" "  Industries")
      (map (lambda (y) (string-trim-right (screen-line y))) '(1 2 3)))
    (test-assert "done" (tui-typewriter-done? w))
    (test-equal "and says so once" 1 (length (tw-done-actions)))
    (set! tw-heard '())
    (tw-idle w 1)
    (test-assert "and types no more" (null? tw-heard))))

(with-test-screen (6 20)
  (take-symbolic-actions!)
  (let ([w (tui-typewriter-new 0 0 3 12 #:text tw-text #:rate 100)])
    (set! tw-heard '())
    (tw-idle w 0.025)
    (test-equal "idle events type at the rate" "We" (string-trim-right (screen-line 0)))
    (tw-idle w 0.005)
    (test-equal "keeping the parts of a character between them" "Wel"
      (string-trim-right (screen-line 0)))
    (tw-idle w 0.004)
    (test-equal "the hook runs once for each event that types" '("l" "We") tw-heard)
    (widget-hide! w)
    (tw-idle w 1)
    (test-equal "it does not type while hidden" "Wel"
      (begin (widget-show! w) (string-trim-right (screen-line 0))))
    (tui-typewriter-set-rate! w 1000)
    (tw-idle w 0.007)
    (test-equal "the rate can change" '("Welcome to" "")
      (map (lambda (y) (string-trim-right (screen-line y))) '(0 1)))))

(with-test-screen (6 20)
  (take-symbolic-actions!)
  (let ([w (tui-typewriter-new 0 0 2 12 #:text tw-text)])
    (tui-typewriter-advance! w 16)
    (test-equal "two lines fit" '("Welcome to" "PIPCO")
      (map (lambda (y) (string-trim-right (screen-line y))) '(0 1)))
    (tui-typewriter-advance! w 2)
    (test-equal "past the bottom, the lines scroll up" '("PIPCO" "I")
      (map (lambda (y) (string-trim-right (screen-line y))) '(0 1)))

    (tui-typewriter-finish! w)
    (test-equal "finish! shows the rest at once" '("PIPCO" "Industries")
      (map (lambda (y) (string-trim-right (screen-line y))) '(0 1)))
    (test-equal "and is done" 1 (length (tw-done-actions)))

    (tui-typewriter-add-text! w " (TM)")
    (test-assert "more text starts it again" (not (tui-typewriter-done? w)))
    (tui-typewriter-advance! w 3)
    (test-equal "typing on from where it was" '("Industries" "(T")
      (map (lambda (y) (string-trim-right (screen-line y))) '(0 1)))

    (tui-typewriter-set-text! w "READY")
    (test-equal "set-text! starts again from the top" '("" "")
      (map (lambda (y) (string-trim-right (screen-line y))) '(0 1)))
    (tui-typewriter-advance! w 5)
    (test-equal "with the new text" "READY" (string-trim-right (screen-line 0)))))

(with-test-screen (6 20)
  (let ([w (tui-typewriter-new 0 0 3 12 #:text "a\n\nb" #:cursor #\█)])
    (tui-typewriter-advance! w 1)
    (test-equal "the cursor follows what is typed" "a█" (string-trim-right (screen-line 0)))
    (tui-typewriter-advance! w 1)
    (test-equal "a line end moves it down" '("a" "█")
      (map (lambda (y) (string-trim-right (screen-line y))) '(0 1)))
    (tui-typewriter-advance! w 2)
    (test-equal "and the cursor goes when it is done" "b"
      (string-trim-right (screen-line 2)))))

(with-test-screen (6 20)
  (let ([w (tui-typewriter-new 0 0 4 10 #:text "one two\nthree"
                               #:border-type 'border-light
                               #:horizontal-alignment 'right)])
    (tui-typewriter-advance! w 2)
    (test-equal "a line is aligned as it will be when typed, inside the border"
      "│ on     │" (string-trim-right (screen-line 1)))
    (tui-typewriter-set-text! w "")
    (test-assert "an empty text is done at once" (tui-typewriter-done? w))
    (widget-resize! w 4 6)
    (test-assert "and so after a resize" (tui-typewriter-done? w))))

(with-test-screen (6 20)
  (let ([w (tui-typewriter-new 0 0 3 12 #:text tw-text)])
    ;; "Welcome to", the line end, "PI": 13 steps.
    (tui-typewriter-advance! w 13)
    (widget-resize! w 3 20)
    (test-equal "when the width changes, it is wrapped again, keeping its place"
      "Welcome to PI" (string-trim-right (screen-line 0)))))

(with-test-screen (6 20)
  (let* ([starts 0]
         [note-start! (lambda (w) (set! starts (1+ starts)))]
         [w (tui-typewriter-new 0 0 3 12 #:text tw-text)])
    (add-hook! typewriter-start-hook note-start!)
    (test-equal "typewriter-start-hook waits for typing" 0 starts)
    (tui-typewriter-advance! w 1)
    (test-equal "it runs when typing starts" 1 starts)
    (tui-typewriter-advance! w 100)
    (test-equal "and not again as it goes on" 1 starts)
    (tui-typewriter-add-text! w " more")
    (tui-typewriter-advance! w 2)
    (test-equal "it runs again for text added when all was typed" 2 starts)
    (tui-typewriter-add-text! w " and more")
    (tui-typewriter-advance! w 1)
    (test-equal "but not for text added while it types" 2 starts)
    (tui-typewriter-set-text! w "New")
    (tui-typewriter-advance! w 1)
    (test-equal "and again for a new text" 3 starts)
    (tui-typewriter-set-text! w "Shown at once")
    (tui-typewriter-finish! w)
    (test-equal "but not for a text shown all at once" 3 starts)
    (set! tw-heard '())
    (tui-typewriter-set-text! w "Quiet")
    (tui-typewriter-advance! w 2 #:silent #t)
    (test-equal "nor for typing with #:silent" 3 starts)
    (test-equal "which runs no typewriter-hook either" '() tw-heard)
    (tui-typewriter-advance! w 1)
    (test-equal "and typing on from it does not start it again" 3 starts)
    (remove-hook! typewriter-start-hook note-start!)
    (take-symbolic-actions!)))

(remove-hook! typewriter-hook tw-note!)

(with-test-screen (5 30)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [w (tui-typewriter-new 0 0 3 12 #:text "abc def")])
    (test-equal "a negative rate is refused" 'out-of-range
      (key (lambda () (tui-typewriter-set-rate! w -5))))
    (test-equal "and not kept" 50 (tui-typewriter-rate w))
    (test-equal "the text is a string" 'wrong-type-arg
      (key (lambda () (tui-typewriter-set-text! w 'abc))))
    (test-equal "and is kept" "abc def" (tui-typewriter-text w))
    (test-equal "a count to type is an integer" 'wrong-type-arg
      (key (lambda () (tui-typewriter-advance! w 1.5))))
    (test-equal "the cursor is a character" 'wrong-type-arg
      (key (lambda () (tui-typewriter-set-cursor! w "_"))))
    (test-equal "a line indent is of a line there is" 'out-of-range
      (key (lambda () (tui-typewriter-line-indent w 5))))
    (test-equal "a new typewriter's text is a string" 'wrong-type-arg
      (key (lambda () (tui-typewriter-new 0 0 3 12 #:text 42))))))

(test-end "tui-typewriter")
