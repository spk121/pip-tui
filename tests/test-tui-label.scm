;;; Tests of (pip-tui tui-label).

(use-modules (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui tui-widget)
             (pip-tui tui-label))

(test-begin "tui-label")

(define (region y x h w)
  (map string-trim-right (screen-region y x h w)))

(with-test-screen (10 30)
  (let ([w (tui-label-new 0 0 3 10 #:text "The quick brown fox jumps")])
    (test-equal "text wraps at word boundaries"
      '("The quick" "brown fox" "jumps") (region 0 0 3 10))
    (test-equal "text" "The quick brown fox jumps" (tui-label-text w))
    (tui-label-set-text! w "Line one\nLine two")
    (test-equal "newlines start new lines, and old text is cleared"
      '("Line one" "Line two" "") (region 0 0 3 10))
    (tui-label-set-text! w "one two three four five six seven")
    (test-equal "text too long for the label is cut off"
      '("one two" "three four" "five six") (region 0 0 3 10))
    (tui-label-set-ellipsize! w #t)
    (test-equal "or ends with a vertical ellipsis"
      '("one two" "three four" "⋮") (region 0 0 3 10))))

(with-test-screen (10 30)
  (let ([w (tui-label-new 0 0 2 8 #:text "a long line of text"
                          #:line-wrap #f)])
    (test-equal "without line-wrap, a long line is cut off"
      '("a long l" "") (region 0 0 2 8))
    (tui-label-set-ellipsize! w #t)
    (test-equal "or ends with an ellipsis"
      '("a long …" "") (region 0 0 2 8))
    (test-equal "line-wrap" #f (tui-label-line-wrap w))))

(with-test-screen (10 30)
  (let ([w (tui-label-new 0 0 2 10 #:text "")])
    (test-equal "empty text" '("" "") (region 0 0 2 10))
    (tui-label-set-text! w "ŞŦŔĀŅĢĘ 世界")
    (test-equal "non-ASCII and wide characters; a line may break between ideographs"
      '("ŞŦŔĀŅĢĘ 世" "界") (region 0 0 2 10))))

(with-test-screen (5 30)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [w (tui-label-new 0 0 1 10 #:text "hi")])
    (test-equal "a label's text is a string" 'wrong-type-arg
      (key (lambda () (tui-label-set-text! w 42))))
    (test-equal "so the label still draws" 'no-error
      (key (lambda () (tui-label-set-ellipsize! w #t))))))

(test-end "tui-label")
