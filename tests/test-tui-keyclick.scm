;;; Tests of the input hook of (pip-tui tui-action) and the key clicks
;;; that (pip-tui audio) attaches to it, and of the tab clicks it
;;; attaches to (pip-tui tui-notebook)'s notebook-change-hook and the
;;; type clicks it attaches to (pip-tui tui-typewriter)'s
;;; typewriter-hook.  The engine is driven by hand,
;;; and no screen is needed: the input is given to run-input-hook as
;;; getch and getmouse would give it.  The clicks need the piptui-audio
;;; extension, and are skipped without it.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
             (ncurses curses)
             (pip-tui tui-action)
             (pip-tui tui-notebook)
             (pip-tui tui-typewriter)
             (pip-tui tui-button)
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
    (test-assert "detach takes it off that hook" (null? (hook->list h))))

  ;; Tab clicks.
  (define (kc-tab-clicks?)
    (%audio-render 'effects 4800)
    (run-hook notebook-change-hook 1 "World Map" #f)
    (kc-loud? (%audio-render 'effects 2400)))
  (test-assert "a page change is silent before" (not (kc-tab-clicks?)))
  (tabclick-attach!)
  (test-assert "tabclick-attach!" (tabclick-attached?))
  (test-assert "the tab click is rendered" (sample-loaded? 'tabclick))
  (test-assert "a page change clicks" (kc-tab-clicks?))
  (test-assert "but a key does not" (not (kc-clicks? #\a)))
  (keyclick-attach!)
  (test-assert "key and tab clicks can both be attached"
    (and (kc-clicks? #\a) (kc-tab-clicks?)))
  (keyclick-detach!)
  (test-assert "detaching one leaves the other" (kc-tab-clicks?))
  (tabclick-detach!)
  (test-assert "tabclick-detach!" (not (tabclick-attached?)))
  (test-assert "a page change is silent after" (not (kc-tab-clicks?)))

  ;; Type clicks.
  (define (kc-type-clicks?)
    (%audio-render 'effects 4800)
    (run-hook typewriter-hook #f "W")
    (kc-loud? (%audio-render 'effects 2400)))
  (test-assert "typing is silent before" (not (kc-type-clicks?)))
  (typeclick-attach!)
  (test-assert "typeclick-attach!" (typeclick-attached?))
  (test-assert "the type click is rendered" (sample-loaded? 'typeclick))
  (test-assert "typing clicks" (kc-type-clicks?))
  (test-assert "but a page change does not" (not (kc-tab-clicks?)))
  (typeclick-detach!)
  (test-assert "typeclick-detach!" (not (typeclick-attached?)))
  (test-assert "typing is silent after" (not (kc-type-clicks?)))

  ;; The drive, and the buttons' sounds.
  (define (kc-sounds-on? hook . args)
    (%audio-render 'effects 48000)
    (apply run-hook hook args)
    (kc-loud? (%audio-render 'effects 2400)))
  (for-each
   (lambda (name attach! detach! attached? sample hook)
     (test-assert (string-append name " is silent before")
       (not (kc-sounds-on? hook #f)))
     (attach!)
     (test-assert (string-append name " attaches") (attached?))
     (test-assert (string-append name " is rendered") (sample-loaded? sample))
     (test-assert (string-append name " sounds") (kc-sounds-on? hook #f))
     (detach!)
     (test-assert (string-append name " detaches")
       (and (not (attached?)) (not (kc-sounds-on? hook #f)))))
   '("the drive" "the button hover" "the button click")
   (list drivegrind-attach! buttonhover-attach! buttonclick-attach!)
   (list drivegrind-detach! buttonhover-detach! buttonclick-detach!)
   (list drivegrind-attached? buttonhover-attached? buttonclick-attached?)
   '(drivegrind buttonhover buttonclick)
   (list typewriter-start-hook button-hover-hook button-press-hook))
  (test-equal "the drive lasts most of a second" 'long
    (begin
      (drivegrind-attach!)
      (%audio-render 'effects 48000)
      (run-hook typewriter-start-hook #f)
      (%audio-render 'effects 24000)
      (let ((later (kc-loud? (%audio-render 'effects 4800))))
        (drivegrind-detach!)
        (if later 'long 'short)))))

(if (audio-available?)
    (kc-run-tests)
    (begin
      (test-skip 1)
      (test-assert "the audio engine is not built" #f)))

(test-end "tui-keyclick")
