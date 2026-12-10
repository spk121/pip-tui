;;; Tests of (pip-tui tui-entry).

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui event)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-entry))

(test-begin "tui-entry")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

(define (actions kind)
  (filter-map (lambda (a) (and (eq? (car a) kind) (cadr a)))
              (take-symbolic-actions!)))

(define (type E str)
  (apply press E (string->list str)))

;; Give the entry the focus, so that it draws its cursor.
(define (focused E)
  (let ([amap (action-map-new '())])
    (action-map-add-action! amap (widget-action-handler) E)
    (action-map-add-focusable! amap E)
    amap))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Editing

(with-test-screen (5 30)
  (let ([e (tui-entry-new 0 0 1 20 #:prompt "> ")])
    (take-symbolic-actions!)
    (test-equal "an empty entry shows its prompt" "> " (car (screen-region 0 0 1 2)))
    (test-equal "typing is used" #t (press e #\H))
    (type e "ello")
    (test-equal "typed text shows after the prompt" "> Hello" (car (region 0 0 1 20)))
    (test-equal "each key sends a change" '("H" "He" "Hel" "Hell" "Hello")
      (actions 'entry-change))
    (test-equal "the text" "Hello" (tui-entry-text e))
    (test-equal "the cursor is at the end" 5 (tui-entry-cursor e))
    (press e KEY_LEFT KEY_LEFT)
    (type e "XY")
    (test-equal "text is inserted at the cursor" "HelXYlo" (tui-entry-text e))
    (press e KEY_BACKSPACE)
    (test-equal "Backspace deletes before the cursor" "HelXlo" (tui-entry-text e))
    (press e #\delete)
    (test-equal "so does DEL" "Hello" (tui-entry-text e))
    (press e KEY_DC)
    (test-equal "Delete deletes at the cursor" "Helo" (tui-entry-text e))
    (press e KEY_HOME)
    (test-equal "Home moves to the start" 0 (tui-entry-cursor e))
    (take-symbolic-actions!)
    (press e KEY_BACKSPACE KEY_LEFT)
    (test-equal "Backspace at the start and Left do nothing" '(0 ())
      (list (tui-entry-cursor e) (actions 'entry-change)))
    (press e KEY_END)
    (test-equal "End moves to the end" 4 (tui-entry-cursor e))
    (press e KEY_RIGHT KEY_DC)
    (test-equal "Right and Delete at the end do nothing" '(4 "Helo")
      (list (tui-entry-cursor e) (tui-entry-text e)))
    (press e #\soh)
    (test-equal "Ctrl-A moves to the start" 0 (tui-entry-cursor e))
    (press e #\enq)
    (test-equal "Ctrl-E moves to the end" 4 (tui-entry-cursor e))
    (press e KEY_LEFT KEY_LEFT #\vt)
    (test-equal "Ctrl-K deletes from the cursor on" "He" (tui-entry-text e))
    (type e "y there")
    (press e KEY_LEFT KEY_LEFT KEY_LEFT KEY_LEFT KEY_LEFT #\nak)
    (test-equal "Ctrl-U deletes before the cursor" '("there" 0)
      (list (tui-entry-text e) (tui-entry-cursor e)))
    (take-symbolic-actions!)
    (test-equal "Enter is used" #t (press e #\newline))
    (test-equal "and submits the text" '("there") (actions 'entry-submit))
    (test-equal "the text stays" "there" (tui-entry-text e))
    (test-equal "Tab is not used" #f (press e #\tab))
    (test-equal "nor Up" #f (press e KEY_UP))
    (test-equal "nor other control keys" #f (press e #\stx))))

(with-test-screen (5 30)
  (let ([e (tui-entry-new 0 0 1 20 #:text "abc" #:max-length 4)])
    (test-equal "the text can be given" "abc" (car (region 0 0 1 20)))
    (type e "de")
    (test-equal "the text cannot grow past max-length" "abcd" (tui-entry-text e))
    (tui-entry-set-text! e "123456")
    (test-equal "even when set" "1234" (tui-entry-text e))
    (test-equal "setting the text puts the cursor at its end" 4 (tui-entry-cursor e))
    (tui-entry-set-cursor! e 1)
    (tui-entry-set-max-length! e 2)
    (test-equal "lowering the limit truncates text and preserves an in-range cursor"
      '("12" 1) (list (tui-entry-text e) (tui-entry-cursor e)))
    (tui-entry-set-max-length! e 0)
    (test-equal "lowering the limit clamps the cursor" '("" 0)
      (list (tui-entry-text e) (tui-entry-cursor e)))
    (tui-entry-set-max-length! e #f)
    (type e "abcd")
    (tui-entry-set-max-length! e 2)
    (take-symbolic-actions!)
    (press e #\newline)
    (test-equal "submission respects a lowered limit" '("ab") (actions 'entry-submit))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The cursor and scrolling

(with-test-screen (5 30)
  (let* ([e (tui-entry-new 0 0 1 10 #:prompt "> " #:text "abc")]
         [fg (widget-text-color e)]
         [bg (widget-bg-color e)])
    (test-equal "without the focus there is no cursor" (list fg bg) (screen-colors 0 5))
    (focused e)
    (test-equal "with the focus, the cursor is a cell in reverse" (list bg fg)
      (screen-colors 0 5))
    (test-equal "the text is not" (list fg bg) (screen-colors 0 4))
    (press e KEY_LEFT)
    (test-equal "the cursor moves" (list (list bg fg) (list fg bg))
      (list (screen-colors 0 4) (screen-colors 0 5)))
    (tui-entry-set-text! e "abcdefghijkl")
    (test-equal "long text scrolls to keep the cursor in view" "> fghijkl"
      (car (region 0 0 1 10)))
    (test-equal "with the cursor in the last column" (list bg fg) (screen-colors 0 9))
    (press e KEY_HOME)
    (test-equal "moving back scrolls back" "> abcdefgh" (car (region 0 0 1 10)))
    (click e 0 5)
    (test-equal "a click moves the cursor" 3 (tui-entry-cursor e))
    (click e 0 9)
    (test-equal "to the character clicked" 7 (tui-entry-cursor e))))

(with-test-screen (5 30)
  (let ([e (tui-entry-new 0 0 1 10 #:prompt "> " #:text "ab")])
    (take-symbolic-actions!)
    (test-equal "a click is used" #t (click e 0 8))
    (test-assert "and asks for the focus" (assq 'focus-request (take-symbolic-actions!)))
    (test-equal "past the end, it moves the cursor to the end" 2 (tui-entry-cursor e))
    (test-equal "a click outside is not used" #f (click e 2 2))))

(with-test-screen (5 30)
  (let ([e (tui-entry-new 0 0 1 8 #:text "日本語の")])
    (focused e)
    (test-equal "wide characters scroll by whole characters" "本語の"
      (car (region 0 0 1 8)))
    (click e 0 2)
    (test-equal "a click on the second cell of a wide character picks it" 2
      (tui-entry-cursor e))))

(with-test-screen (5 30)
  (let ([e (tui-entry-new 0 0 3 12 #:border-type 'border-light #:text "hi")])
    (test-equal "it can have a border"
      '("┌──────────┐" "│hi        │" "└──────────┘") (region 0 0 3 12))))

(with-test-screen (5 30)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [e (tui-entry-new 0 0 1 20 #:text "abc")])
    (test-equal "a negative maximum length is refused" 'wrong-type-arg
      (key (lambda () (tui-entry-set-max-length! e -1))))
    (test-equal "and not kept" #f (tui-entry-max-length e))
    (test-equal "the text is a string" 'wrong-type-arg
      (key (lambda () (tui-entry-set-text! e 'abc))))
    (test-equal "the cursor is an integer" 'wrong-type-arg
      (key (lambda () (tui-entry-set-cursor! e 1.5))))
    (test-equal "the prompt is a string" 'wrong-type-arg
      (key (lambda () (tui-entry-set-prompt! e 42))))
    (test-equal "so the entry still draws" 'no-error
      (key (lambda () (tui-entry-set-text! e "abcd"))))
    (test-equal "a new entry's prompt is a string too" 'wrong-type-arg
      (key (lambda () (tui-entry-new 0 0 1 20 #:prompt #\>))))))

(test-end "tui-entry")
