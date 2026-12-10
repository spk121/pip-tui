;;; Tests of (pip-tui tui-form).

;;; tui-form-run reads the keyboard itself, so these tests push the
;;; keys back with ungetch for it to read.  The test screen reads its
;;; input from /dev/null, so when the keys run out, getch returns #f and
;;; the form is cancelled.

(use-modules (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             ((pip-tui tui-action) #:select (input-hook))
             (pip-tui tui-form))

(test-begin "tui-form")

(define (feed . keys)
  "Give KEYS to the next form to read, in order."
  ;; ungetch pushes each key in front of the others.
  (for-each ungetch (reverse keys)))

(define run-form tui-form-run)

(define %read-key (@@ (pip-tui tui-form) %read-key))

(define (type str) (string->list str))

(with-test-screen (12 40)
  (apply feed (append (type "Nell") '(#\newline) (type "12") '(#\newline)))
  (test-equal "Enter moves through the fields, and submits on the last"
    '((name . "Nell") (level . "12"))
    (run-form '((name "Name" 10) (level "Level" 3)))))

(with-test-screen (12 40)
  (let* ([seen '()]
         [note! (lambda (input) (set! seen (cons input seen)))])
    (add-hook! input-hook note!)
    (apply feed (append (type "ab") '(#\newline)))
    (run-form '((name "Name" 10)))
    (remove-hook! input-hook note!)
    (test-equal "each key the form reads runs the input hook"
      '(#\a #\b #\newline) (reverse seen))))

(with-test-screen (12 40)
  (apply feed (append (type "x") '(#\esc)))
  (test-equal "Escape cancels" #f (run-form '((name "Name" 10)))))

(with-test-screen (12 40)
  (feed #\x)
  (test-equal "so does running out of input" #f (run-form '((name "Name" 10)))))

(with-test-screen (12 40)
  (feed #\newline)
  (test-equal "a field starts with its default" '((name . "Nell"))
    (run-form '((name "Name" 10 #:default "Nell")))))

(with-test-screen (12 40)
  (apply feed (append '(#\tab) (type "B") (list KEY_BTAB) (type "A")
                      (list KEY_DOWN #\newline)))
  (test-equal "Tab and Down go to the next field, Shift-Tab to the previous"
    '((a . "A") (b . "B"))
    (run-form '((a "A" 5) (b "B" 5)))))

(with-test-screen (12 40)
  (apply feed (append (list KEY_BACKSPACE KEY_HOME KEY_DC) (type "n")
                      (list KEY_END) (type "s") (list KEY_LEFT KEY_LEFT KEY_RIGHT)
                      (type "!") '(#\newline)))
  (test-equal "the editing keys" '((name . "nelle!s"))
    (run-form '((name "Name" 10 #:default "Nelle")))))

(with-test-screen (12 40)
  (apply feed (append (type "99") '(#\newline)
                      (list KEY_BACKSPACE KEY_BACKSPACE) (type "42") '(#\newline)))
  (test-equal "the form is not submitted while a field is not valid"
    '((level . "42"))
    (run-form '((level "Level" 3 #:type (TYPE_INTEGER 0 1 50))))))

(with-test-screen (12 40)
  ;; Look at the screen while the form is waiting for its next key.
  (let ([seen #f])
    (apply feed (append '(#\newline) (type "99") '(#\newline)))
    (parameterize ([%read-key
                    (lambda (win)
                      (or (getch win)
                          (begin (set! seen (map screen-line (iota 8))) #f)))])
      (run-form '((name "Name" 6) (level "Level" 3 #:type (TYPE_INTEGER 0 1 50)))
                #:y 0 #:x 0))
    (test-equal "the labels are drawn beside the fields" "Name"
      (string-trim-both (substring (list-ref seen 2) 1 8)))
    (test-equal "the second label" "Level"
      (string-trim-both (substring (list-ref seen 4) 1 8)))
    (test-assert "an invalid field is reported"
      (string-contains (list-ref seen 6) "That is not a valid value."))))

(with-test-screen (12 40)
  (apply feed (append (type "secret") '(#\newline)))
  (test-equal "a password field still returns its text" '((pw . "secret"))
    (run-form '((pw "Password" 10 #:password? #t)))))

(with-test-screen (12 40)
  (let ([label (tui-label-new 4 0 3 40 #:text "Under the form\nstill here")])
    (screen-refresh!)
    (feed #\esc)
    (run-form '((name "Name" 10)) #:title "Name")
    (test-equal "the screen under the form is drawn again afterwards"
      '("Under the form" "still here") (map screen-line '(4 5)))))

(with-test-screen (12 20)
  (let ([label (tui-label-new 0 0 1 20 #:text "Still here")])
    (screen-refresh!)
    (test-equal "an undersized screen cancels before opening the form" #f
      (run-form '((name "Name" 20))))
    (test-equal "the screen remains intact" "Still here" (screen-line 0))))

(with-test-screen (5 40)
  (test-equal "an insufficient height cancels the form" #f
    (run-form '((name "Name" 10)))))

(with-test-screen (12 40)
  (test-equal "an explicitly positioned form must fit" #f
    (run-form '((name "Name" 10)) #:x 15)))

(with-test-screen (12 40)
  (feed KEY_RESIZE)
  (test-equal "resizing cancels the form" #f (run-form '((name "Name" 10))))
  (test-equal "the resize reaches the main loop" KEY_RESIZE (getch (stdscr))))

(with-test-screen (12 40)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))])
    (test-equal "a form has fields" 'wrong-type-arg
      (key (lambda () (run-form '()))))
    (test-equal "each with a label, a string" 'wrong-type-arg
      (key (lambda () (run-form '((name name 10))))))
    (test-equal "and a positive width" 'wrong-type-arg
      (key (lambda () (run-form '((name "Name" 0))))))
    (test-equal "its options are keywords and values" 'wrong-type-arg
      (key (lambda () (run-form '((name "Name" 10 #:default))))))))

(test-end "tui-form")
