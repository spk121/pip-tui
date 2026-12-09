;;; Tests of (pip-tui tui-form).

;;; tui-form-run reads the keyboard itself, so these tests give it the
;;; keys to read with #:read-key.  When the keys run out, the form is
;;; cancelled.

(use-modules (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui tui-widget)
             (pip-tui tui-label)
             (pip-tui tui-form))

(test-begin "tui-form")

(define keys '())

(define (feed . ks)
  "Give KEYS to the next form to read, in order."
  (set! keys ks))

(define (read-key win)
  (and (pair? keys)
       (let ([k (car keys)])
         (set! keys (cdr keys))
         k)))

(define (run-form fields . args)
  (apply tui-form-run fields #:read-key read-key args))

(define (type str) (string->list str))

(with-test-screen (12 40)
  (apply feed (append (type "Nate") '(#\newline) (type "12") '(#\newline)))
  (test-equal "Enter moves through the fields, and submits on the last"
    '((name . "Nate") (level . "12"))
    (run-form '((name "Name" 10) (level "Level" 3)))))

(with-test-screen (12 40)
  (apply feed (append (type "x") '(#\esc)))
  (test-equal "Escape cancels" #f (run-form '((name "Name" 10)))))

(with-test-screen (12 40)
  (feed #\x)
  (test-equal "so does running out of input" #f (run-form '((name "Name" 10)))))

(with-test-screen (12 40)
  (feed #\newline)
  (test-equal "a field starts with its default" '((name . "Nate"))
    (run-form '((name "Name" 10 #:default "Nate")))))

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
  (test-equal "the editing keys" '((name . "natee!s"))
    (run-form '((name "Name" 10 #:default "Natee")))))

(with-test-screen (12 40)
  (apply feed (append (type "99") '(#\newline)
                      (list KEY_BACKSPACE KEY_BACKSPACE) (type "42") '(#\newline)))
  (test-equal "the form is not submitted while a field is not valid"
    '((level . "42"))
    (run-form '((level "Level" 3 #:type (TYPE_NUMERIC 0 1 50))))))

(with-test-screen (12 40)
  ;; Look at the screen while the form is waiting for its next key.
  (let ([seen #f])
    (set! keys (append '(#\newline) (type "99") '(#\newline)))
    (run-form '((name "Name" 6) (level "Level" 3 #:type (TYPE_NUMERIC 0 1 50)))
              #:y 0 #:x 0
              #:read-key (lambda (win)
                           (if (null? keys)
                               (begin (set! seen (map screen-line (iota 8))) #f)
                               (read-key win))))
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

(test-end "tui-form")
