(use-modules (srfi srfi-64) (pip-tui string-lib))

(test-begin "string-lib")

(test-equal "width ascii" 5 (string-width "hello"))
(test-equal "width wide CJK" 4 (string-width "日本"))
(test-equal "a NUL does not end a string's width" 4
  (string-width (string #\a #\b #\nul #\c #\d)))
(test-equal "substring-width" 2 (substring-width "a日b" 1 2))

(test-equal "crlf->lf" "a\nb\nc" (string-convert-crlf-to-lf "a\r\nb\r\nc"))
(test-equal "remove trailing ws" "abc" (string-remove-trailing-whitespace "abc   "))
(test-equal "remove trailing ws: all ws" "" (string-remove-trailing-whitespace "   "))

(test-equal "pad end" "ab   " (string-pad-end-to-width "ab" 5))
(test-equal "pad beginning" "   ab" (string-pad-beginning-to-width "ab" 5))
(test-equal "pad both" " ab  " (string-pad-beginning-and-end-to-width "ab" 5))
(test-equal "pad wide" "日 " (string-pad-end-to-width "日" 3))
(test-equal "pad: already wide enough" "abcdef" (string-pad-end-to-width "abcdef" 3))

(test-equal "untabify" "a    b" (string-untabify "a\tb" 4))

(test-equal "trim to width" "abc" (string-trim-right-to-width "abcdef" 3))
(test-equal "trim to width, wide chars" "日" (string-trim-right-to-width "日本" 3))

(test-equal "render left" '("one  " "two  ")
  (string-render "one two" 4 5 'left #f))
(test-equal "render right" '("  one" "  two")
  (string-render "one two" 4 5 'right #f))
(test-equal "render newline" '("ab" "cd")
  (string-render "ab\ncd" 4 10 'none #f))
(test-equal "render: a line that fills the width exactly is kept"
  '("three four" "five")
  (string-render "three four five" 4 10 'none #f))
(test-equal "render: a last line one column too wide is broken"
  '("abcd" "efghij")
  (string-render "abcd efghij" 4 10 'none #f))
(test-equal "render: also before a newline"
  '("abcd" "efghij" "xy")
  (string-render "abcd efghij\nxy" 4 10 'none #f))
(test-equal "render: a line broken after a hyphen takes as much as fits"
  '("ab-" "cd-ef")
  (string-render "ab-cd-ef" 4 5 'none #f))
(test-equal "render: wide characters break where they fit"
  '("世界" "你好" "世界")
  (string-render "世界你好世界" 4 5 'none #f))
(test-equal "render: blank lines are kept"
  '("a" "" "b")
  (string-render "a\n\nb" 4 5 'none #f))

(test-equal "find brace pairs" '((1 3) (6 8))
  (string-find-brace-pairs "a[b]cd[e]" #\[ #\]))
(test-equal "find brace pairs, list" '((0 1 1 1))
  (string-list-find-brace-pairs '("a[bc" "d]e") #\[ #\]))

(test-equal "substring-list single" '("bc") (substring-list '("abcd") 0 1 0 3))
(test-equal "substring-list multi" '("cd" "ef" "g")
  (substring-list (list "abcd" "ef" "ghi") 0 2 2 1))

(test-equal "string-list-length" 6 (string-list-length '("ab" "cd" "ef")))
(test-equal "truncate!" '("ab" "c")
  (string-list-truncate! (list "ab" "cd" "ef") 3))
(test-equal "remainder" '("d" "ef")
  (string-list-remainder (list "ab" "cd" "ef") 3))

(test-error "a width to split at is not negative" #t
  ((@ (pip-tui unistring) string-split-at-line-breaks) "a b" -1))

(define (strlib-error-key thunk)
  (catch #t (lambda () (thunk) 'no-error) (lambda (key . args) key)))

(test-equal "remainder: a negative count is out of range" 'out-of-range
  (strlib-error-key (lambda () (string-list-remainder (list "ab") -1))))
(test-equal "truncate!: a negative count is out of range" 'out-of-range
  (strlib-error-key (lambda () (string-list-truncate! (list "ab") -1))))
(test-equal "truncate!: the list holds strings" 'wrong-type-arg
  (strlib-error-key (lambda () (string-list-truncate! (list "ab" 3) 3))))
(test-equal "trim to width: a negative width is out of range" 'out-of-range
  (strlib-error-key (lambda () (string-trim-right-to-width "abc" -1))))
(test-equal "untabify: a negative tab size is out of range" 'out-of-range
  (strlib-error-key (lambda () (string-untabify "a\tb" -1))))
(test-equal "pad: the width is an integer" 'wrong-type-arg
  (strlib-error-key (lambda () (string-pad-end-to-width "ab" "5"))))
(test-equal "render: the width is not negative" 'out-of-range
  (strlib-error-key (lambda () (string-render "ab" 8 -1 'left #f))))
(test-equal "substring-list: the first line is in the list" 'out-of-range
  (strlib-error-key (lambda () (substring-list '("ab") 1 0 1 1))))
(test-equal "brace pairs: the braces are characters" 'wrong-type-arg
  (strlib-error-key (lambda () (string-find-brace-pairs "{a}" "{" "}"))))

(test-end "string-lib")
