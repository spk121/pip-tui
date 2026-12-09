;;; Tests of the input hook of (pip-tui tui-action) and the key clicks
;;; that (pip-tui audio) attaches to it.  The engine is driven by hand,
;;; and no screen is needed: the input is given to run-input-hook as
;;; getch and getmouse would give it.  The clicks need the piptui-audio
;;; extension, and are skipped without it.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
             (ncurses curses)
             (pip-tui tui-action)
             (pip-tui audio))

(test-begin "tui-keyclick")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The input hook

(define kc-seen '())
(define (kc-note! input) (set! kc-seen (cons input kc-seen)))

(define (kc-runs? input)
  (set! kc-seen '())
  (run-input-hook input)
  (equal? kc-seen (list input)))

(add-hook! input-hook kc-note!)
(test-assert "a character runs the hook" (kc-runs? #\a))
(test-assert "so does a key code" (kc-runs? KEY_UP))
(test-assert "but not a resize" (not (kc-runs? KEY_RESIZE)))
(test-assert "nor KEY_MOUSE itself" (not (kc-runs? KEY_MOUSE)))
(test-assert "nor no input" (not (kc-runs? #f)))
(test-assert "a mouse button press runs it"
  (kc-runs? (list 0 3 4 0 BUTTON1_PRESSED)))
(test-assert "so does a click" (kc-runs? (list 0 3 4 0 BUTTON3_CLICKED)))
(test-assert "but not a release"
  (not (kc-runs? (list 0 3 4 0 BUTTON1_RELEASED))))
(test-assert "nor a movement"
  (not (kc-runs? (list 0 3 4 0 REPORT_MOUSE_POSITION))))
(remove-hook! input-hook kc-note!)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Key clicks

(define (kc-loud? bv)
  ;; Whether any frame of BV is not silent.
  (let loop ((i 0))
    (and (< i (bytevector-length bv))
         (or (> (abs (bytevector-ieee-single-native-ref bv i)) 1e-4)
             (loop (+ i 4))))))

(define (kc-clicks? input)
  ;; Whether INPUT, given to the input hook, makes the effects stream
  ;; play anything in the next 50 ms.
  (%audio-render 'effects 4800)
  (run-input-hook input)
  (kc-loud? (%audio-render 'effects 2400)))

(define (kc-run-tests)
  (test-assert "nothing is attached at first" (not (keyclick-attached?)))
  (test-assert "a key is silent before" (not (kc-clicks? #\a)))
  (keyclick-attach!)
  (test-assert "keyclick-attach!" (keyclick-attached?))
  (test-assert "the click is rendered" (sample-loaded? 'keyclick))
  (test-assert "a key clicks" (kc-clicks? #\a))
  (test-assert "so does a mouse press" (kc-clicks? (list 0 1 1 0 BUTTON1_PRESSED)))
  (test-assert "but not a movement"
    (not (kc-clicks? (list 0 1 1 0 REPORT_MOUSE_POSITION))))
  (keyclick-attach!)
  (test-equal "attaching again replaces the click" 1
    (length (hook->list input-hook)))
  (keyclick-detach!)
  (test-assert "keyclick-detach!" (not (keyclick-attached?)))
  (test-assert "a key is silent after" (not (kc-clicks? #\a)))
  (test-assert "detaching twice does nothing" (begin (keyclick-detach!) #t))
  (test-error "an unknown sample is an error" #t
    (keyclick-attach! #:sample 'no-such-click))
  (test-assert "and attaches nothing" (not (keyclick-attached?)))

  (let ((h (make-hook 1)))
    (keyclick-attach! #:hook h #:volume 0.5)
    (test-assert "any hook will do" (begin (%audio-render 'effects 4800)
                                           (run-hook h #\x)
                                           (kc-loud? (%audio-render 'effects 2400))))
    (test-assert "and the main loop's is left alone"
      (null? (hook->list input-hook)))
    (keyclick-detach!)
    (test-assert "detach takes it off that hook" (null? (hook->list h)))))

(if (audio-available?)
    (kc-run-tests)
    (begin
      (test-skip 1)
      (test-assert "the audio engine is not built" #f)))

(test-end "tui-keyclick")
