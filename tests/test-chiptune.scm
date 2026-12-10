;;; Tests of the chiptune generator: tunes, chiptune sources, song files
;;; from (pip-tui chiptune), and radio stations of them.  The engine is
;;; driven by hand.  They need the piptui-audio extension, and are
;;; skipped without it.
;;;
;;; Each voice is scaled by 1/4.  A note of duty 1 holds its first level
;;; for each period, which makes levels easy to check; its frequency is
;;; at least 20 Hz.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
             (pip-tui audio)
             (pip-tui chiptune)
             (pip-tui radio))

(test-begin "chiptune")

(define ct-dir
  (let ((d (string-append (or (getenv "TMPDIR") "/tmp")
                          "/pip-tui-chiptune-" (number->string (getpid)))))
    (unless (file-exists? d) (mkdir d))
    d))

(define (ct-file name text)
  (let ((path (string-append ct-dir "/" name)))
    (call-with-output-file path (lambda (port) (display text port)))
    path))

(define (ct-left bv i) (bytevector-ieee-single-native-ref bv (* 8 i)))
(define (ct-right bv i) (bytevector-ieee-single-native-ref bv (+ 4 (* 8 i))))
(define (ct-near? a b) (< (abs (- a b)) 1e-6))

(define (ct-effect name n)
  "Play the sample NAME as an effect and return its first N frames."
  (%audio-reset!)
  (effect-play! name)
  (%audio-render 'effects n))

(define (ct-music source n)
  "Play SOURCE as the music, from silence, and return its first N
frames."
  (%audio-reset!)
  (music-play! source #:fade 0)
  (%audio-feed)
  (%audio-render 'music n))

(define (dc tune voice time length level)
  ;; A note that holds LEVEL for LENGTH seconds.
  (tune-note! tune voice time #:freq 0 #:duty 1 #:attack 0 #:decay 0 #:release 0
              #:sustain length #:level level #:sustain-level level))

(define ct-now 0)
(define (ct-clock) ct-now)

(define (ct-levels n)
  "Play N frames of music in steps of 100, taking events and keeping
the clock, and return the levels heard, each once, leaving out fades."
  (let loop ((left n) (acc '()))
    (if (<= left 0)
        (reverse acc)
        (let ((bv (%audio-render 'music 100)))
          (set! ct-now (+ ct-now 100/48000))
          (audio-take-events)
          (%audio-feed)
          (let ((v (ct-left bv 50)))
            (loop (- left 100)
                  (if (or (not (memv v '(0.0 0.0625 0.125 0.25)))
                          (and (pair? acc) (= v (car acc))))
                      acc
                      (cons v acc))))))))

(define (run-tests)
  (test-equal "pitch->frequency" 440. (pitch->frequency 'a4))
  (test-equal "an octave up" 880. (pitch->frequency 'a5))
  (test-assert "middle C" (< (abs (- (pitch->frequency 'c4) 261.6256)) 1e-3))
  (test-equal "sharps and flats" (pitch->frequency 'c#4) (pitch->frequency 'db4))
  (test-error "not a pitch" #t (pitch->frequency 'h2))

  ;; A square wave of 1 kHz is 24 frames high and 24 low.
  (let ((t (make-tune)))
    (tune-note! t 0 0 #:freq 1000 #:attack 0 #:decay 0 #:sustain 0.01 #:release 0
                #:sustain-level 0.5)
    (tune-end! t)
    (test-equal "tune-length" 1/100 (tune-length t))
    (sample-render! 'square t)
    (test-equal "it renders to a sample of its length" 1/100 (sample-duration 'square))
    (let ((bv (ct-effect 'square 500)))
      (test-assert "a square wave, high"
        (every (lambda (i) (ct-near? 0.125 (ct-left bv i))) '(0 10 22 48 70)))
      (test-assert "and low"
        (every (lambda (i) (ct-near? -0.125 (ct-left bv i))) '(25 40 46 73 94)))
      (test-assert "in both channels" (= (ct-left bv 10) (ct-right bv 10)))
      (test-equal "and then silence" 0.0 (ct-left bv 490))))

  ;; Voices add up, and a note cuts off the one before on its voice.
  (let ((t (make-tune)))
    (dc t 0 0 0.01 1)
    (dc t 1 0 0.01 0.5)
    (dc t 0 0.005 0.002 0.25)
    (tune-end! t 0.01)
    (sample-render! 'voices t)
    (let ((bv (ct-effect 'voices 480)))
      (test-equal "voices add up" 0.375 (ct-left bv 100))
      (test-equal "a note cuts off the one before on its voice"
        0.1875 (ct-left bv 300))
      (test-equal "which does not come back when it ends"
        0.125 (ct-left bv 400))))

  ;; Rendering is the same from any point, noise included.
  (let ((t (make-tune)))
    (tune-note! t 0 0 #:pitch 'a4 #:sustain 0.5 #:attack 0.05 #:decay 0.1)
    (tune-note! t 1 0.1 #:freqs '(200 400 300 100) #:wave 'sine #:duty 0.3)
    (tune-note! t 2 0.2 #:freq 2000 #:noise #t #:sustain 0.3)
    (tune-end! t)
    (sample-render! 'whole t)
    (let ((whole (ct-effect 'whole 48000))
          (part (ct-music (chiptune-source t #:start 1/4) 4800)))
      (test-assert "a tune started part way sounds as it would have"
        (every (lambda (i) (ct-near? (ct-left whole (+ 12000 i)) (ct-left part i)))
               (iota 4000 300)))
      (test-assert "with noise that is not silence"
        (any (lambda (i) (> (abs (ct-left part i)) 0.01)) (iota 1000 300)))))

  ;; The commit point: rendering stops there until it moves on.
  (let ((t (make-tune)))
    (dc t 0 0 1 1)
    (tune-commit! t 1/10)
    (test-equal "tune-commit-point" 1/10 (tune-commit-point t))
    (test-error "a note before the commit point is an error" #t
      (dc t 1 0.05 0.1 1))
    (let ((bv (ct-music (chiptune-source t) 6000)))
      (test-equal "it plays up to the commit point" 0.25 (ct-left bv 4700))
      (test-equal "and stops there" 0.0 (ct-left bv 5000)))
    (test-equal "the music is still playing, paused at the commit point"
      1/10 (cdr (music-position)))
    (dc t 1 0.2 0.1 0.5)
    (tune-commit! t 0.3)
    (%audio-feed)
    (let ((bv (%audio-render 'music 9600)))
      (test-equal "when it moves on, the music goes on" 0.25 (ct-left bv 100))
      (test-equal "with the notes added since" 0.375 (ct-left bv 4900))))

  ;; A frequency that starts at 0 plays at 20 Hz, so that it rises to
  ;; the next within 0.05 s.
  (let ((t (make-tune)))
    (tune-note! t 0 0 #:freqs '(0 1000 1000 1000) #:attack 0.01 #:decay 0
                #:sustain 0.1 #:release 0 #:sustain-level 1)
    (tune-end! t)
    (sample-render! 'rising t)
    (let ((bv (ct-effect 'rising 4320)))
      ;; 0.01 s of 1 kHz at full level is 20 changes between +-0.25.
      (test-assert "a frequency that starts at 0 rises to the next"
        (let loop ((i 3361) (changes 0))
          (if (< i 3840)
              (loop (1+ i)
                    (if (and (ct-near? 0.25 (abs (ct-left bv i)))
                             (not (= (ct-left bv i) (ct-left bv (1- i)))))
                        (1+ changes)
                        changes))
              (<= 19 changes 21))))))

  ;; A reader that starts past the commit point waits for it, so that it
  ;; starts the notes added before its start as they would have played.
  (let ((t (make-tune)))
    (dc t 0 0 1 1)
    (dc t 2 0.05 0.25 1)
    (tune-commit! t 1/10)
    (let ((bv (ct-music (chiptune-source t #:start 3/10) 100)))
      (test-equal "a reader past the commit point waits" 0.0 (ct-left bv 50)))
    (dc t 1 0.2 0.15 0.5)
    (dc t 3 0.25 0.5 0.25)
    (tune-commit! t 1)
    (%audio-feed)
    (let ((bv (%audio-render 'music 4800)))
      (test-equal "then plays the notes added before its start" 0.4375
        (ct-left bv 1000))
      (test-equal "for as long as they would have played" 0.3125
        (ct-left bv 3000))))

  ;; Song files.
  (let* ((path (ct-file "march.chip" "
;; A test song.
(chiptune-song
  (title \"March\")
  (length 0.3)
  (note 0 0 #:freq 0 #:duty 1 #:attack 0 #:decay 0 #:release 0 #:sustain 0.1
        #:level 1 #:sustain-level 1)
  (repeat 3 0.05
    (note 1 0.1 #:freq 0 #:duty 1 #:attack 0 #:decay 0 #:release 0 #:sustain 0.02
          #:level 0.5 #:sustain-level 0.5)))
"))
         (t (load-chiptune-song path)))
    (test-assert "chiptune-song-file?" (chiptune-song-file? path))
    (test-assert "not a sound file" (not (chiptune-song-file? (ct-file "x.txt" "hello"))))
    (test-assert "nor one that is not there"
      (not (chiptune-song-file? (string-append ct-dir "/none.chip"))))
    (test-equal "a song's title" "March" (chiptune-song-title t))
    (test-equal "and length" 3/10 (tune-length t))
    (sample-render! 'march t)
    (let ((bv (ct-effect 'march 14400)))
      (test-equal "its notes" 0.25 (ct-left bv 2400))
      (test-equal "repeat"
        '(0.125 0.0 0.125 0.0 0.125 0.0)
        (map (lambda (s) (ct-left bv (inexact->exact (round (* s 48000)))))
             '(0.11 0.13 0.16 0.18 0.21 0.23)))
      (test-equal "and the rest at its end" 0.0 (ct-left bv 14000)))
    (test-error "a song with a bad action is an error" #t
      (load-chiptune-song (ct-file "bad.chip" "(chiptune-song (note 9 0))")))
    (test-equal "a negative length is an error in the song" 'misc-error
      (catch #t
        (lambda () (load-chiptune-song (ct-file "neglen.chip" "(chiptune-song (length -1))")))
        (lambda (key . args) key)))
    (test-error "as is a file that is not a song" #t
      (load-chiptune-song (ct-file "notsong.chip" "(hello)"))))

  ;; A live station of chiptune songs, tuned in 1000 times round, 0.02
  ;; s into its second song: the rest of it, then round to the first.
  (let* ((a (ct-file "a.chip" "(chiptune-song (note 0 0 #:freq 0 #:duty 1 #:attack 0 #:decay 0
         #:release 0 #:sustain 0.1 #:level 1 #:sustain-level 1))"))
         (b (ct-file "b.chip" "(chiptune-song (note 0 0 #:freq 0 #:duty 1 #:attack 0 #:decay 0
         #:release 0 #:sustain 0.05 #:level 0.5 #:sustain-level 0.5))"))
         (st (make-station "Chip" (list a b) #:mode 'live #:clock ct-clock)))
    (test-equal "a station of chiptune songs" 3/20 (station-length st))
    (radio-off! #:fade 0)
    (%audio-reset!)
    (set! ct-now (+ (* 3/20 1000) 3/25))
    (radio-tune! st #:fade 0)
    (%audio-feed)
    (test-equal "plays live, and round" '(0.125 0.25 0.125) (ct-levels 8000))
    (radio-off! #:fade 0)))

(if (audio-available?)
    (run-tests)
    (begin
      (test-skip 1)
      (test-assert "the audio engine is not built" #f)))

(for-each (lambda (f)
            (let ((p (string-append ct-dir "/" f)))
              (when (file-exists? p) (delete-file p))))
          '("march.chip" "x.txt" "bad.chip" "notsong.chip" "a.chip" "b.chip" "neglen.chip"))
(rmdir ct-dir)

(test-end "chiptune")
