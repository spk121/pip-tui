;;; Tests of the audio engine, (pip-tui audio), driven by hand as a
;;; sound server would drive it.  They need the piptui-audio extension,
;;; and are skipped without it.
;;;
;;; The sound files are written here, with values that 16-bit samples
;;; hold exactly, such as 0.5 and 0.25, so that frames can be checked
;;; for exact values.  A play that cuts in fades in over 240 frames, 5
;;; ms, so as not to click, and no fade of a cut is shorter.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
             (rnrs io ports)
             (pip-tui audio))

(test-begin "audio-engine")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers

(define dir
  (let ((d (string-append (or (getenv "TMPDIR") "/tmp")
                          "/pip-tui-audio-" (number->string (getpid)))))
    (unless (file-exists? d) (mkdir d))
    d))

(define (write-wav name rate channels n proc)
  "Write the WAV file NAME, of N frames of 16-bit samples, where
(PROC FRAME CHANNEL) gives each sample, from -1 to 1.  Return its path."
  (let* ((path (string-append dir "/" name))
         (data (* n channels 2))
         (bv (make-bytevector (+ 44 data) 0)))
    (define (u32! i v) (bytevector-u32-set! bv i v (endianness little)))
    (define (u16! i v) (bytevector-u16-set! bv i v (endianness little)))
    (bytevector-copy! (string->utf8 "RIFF") 0 bv 0 4)
    (u32! 4 (+ 36 data))
    (bytevector-copy! (string->utf8 "WAVEfmt ") 0 bv 8 8)
    (u32! 16 16)
    (u16! 20 1)
    (u16! 22 channels)
    (u32! 24 rate)
    (u32! 28 (* rate channels 2))
    (u16! 32 (* channels 2))
    (u16! 34 16)
    (bytevector-copy! (string->utf8 "data") 0 bv 36 4)
    (u32! 40 data)
    (do ((f 0 (1+ f))) ((= f n))
      (do ((c 0 (1+ c))) ((= c channels))
        (bytevector-s16-set! bv (+ 44 (* 2 (+ c (* f channels))))
                             (max -32768 (min 32767 (round->exact (* 32768 (proc f c)))))
                             (endianness little))))
    (call-with-output-file path
      (lambda (port) (put-bytevector port bv))
      #:binary #t)
    path))

(define (round->exact x) (inexact->exact (round x)))

(define (constant v) (lambda (f c) v))

(define (left bv i) (bytevector-ieee-single-native-ref bv (* 8 i)))
(define (right bv i) (bytevector-ieee-single-native-ref bv (+ 4 (* 8 i))))
(define (both bv i) (list (left bv i) (right bv i)))

(define (near? a b) (< (abs (- a b)) 1e-5))
(define (near-list? as bs) (every near? as bs))

(define (frames n) (/ n audio-rate))

(define (render stream n) (%audio-render stream n))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (run-tests)
  (define const-path
    (write-wav "const.wav" 48000 2 4800 (lambda (f c) (if (zero? c) 0.5 -0.25))))
  (define short-path (write-wav "short.wav" 48000 2 100 (constant 0.5)))
  (define quiet-path (write-wav "quiet.wav" 48000 2 1000 (constant 0.0625)))
  (define mono44-path (write-wav "mono44.wav" 44100 1 44100 (constant 0.5)))
  ;; 5.1, with 0.5 at the centre and 0.25 at the front left.
  (define surround-path
    (write-wav "surround.wav" 48000 6 4800
               (lambda (f c) (case c ((2) 0.5) ((0) 0.25) (else 0)))))
  (define ramp-path (write-wav "ramp.wav" 48000 2 100 (lambda (f c) (/ (1+ f) 4096))))
  (define a-path (write-wav "a.wav" 48000 2 1000 (constant 0.25)))
  (define b-path (write-wav "b.wav" 48000 2 500 (constant 0.5)))
  (define count-path (write-wav "count.wav" 48000 2 4000 (lambda (f c) (/ f 4096))))
  (define long-path (write-wav "long.wav" 48000 2 48000 (constant 0.5)))
  (define wrap-path
    (write-wav "wrap.wav" 48000 2 (* 6 48000) (lambda (f c) (/ (modulo f 4096) 4096))))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Samples and effects

  (sample-load! 'const const-path)
  (sample-load! 'short short-path)
  (sample-load! 'quiet quiet-path)
  (sample-load! 'mono44 mono44-path)
  (sample-load! 'surround surround-path)
  (sample-load! 'ramp ramp-path)

  (test-equal "sample-duration" 1/10 (sample-duration 'const))
  (test-assert "sample-loaded?" (and (sample-loaded? 'const) (not (sample-loaded? 'nothing))))
  (test-error "an unknown sample is an error" #t (effect-play! 'nothing))
  (test-error "so is a file that is not sound" #t
    (sample-load! 'bad (string-append dir "/no-such-file.wav")))

  (%audio-reset!)
  (effect-play! 'const)
  (let ((bv (render 'effects 4810)))
    (test-equal "an effect plays its sample, left and right" '(0.5 -0.25) (both bv 0))
    (test-equal "to its last frame" '(0.5 -0.25) (both bv 4799))
    (test-equal "then stops" '(0.0 0.0) (both bv 4800)))

  (%audio-reset!)
  (effect-play! 'short #:at (frames 1000))
  (let ((bv (render 'effects 2000)))
    (test-equal "an effect at a time starts on that frame"
      '(0.0 0.5 0.5 0.0)
      (map (lambda (i) (left bv i)) '(999 1000 1099 1100))))
  (test-equal "effect-time counts the frames played" (frames 2000) (effect-time))
  (effect-play! 'short #:at 0)
  (test-equal "an effect at a time gone by plays at once" 0.5
    (left (render 'effects 1) 0))

  (%audio-reset!)
  (effect-play! 'short #:pan -1)
  (test-equal "pan -1 is all left" '(0.5 0.0) (both (render 'effects 1) 0))
  (%audio-reset!)
  (effect-play! 'short #:pan 0.5)
  (test-equal "pan 0.5 is half left" '(0.25 0.5) (both (render 'effects 1) 0))
  (%audio-reset!)
  (effect-play! 'short #:volume 0.5)
  (test-equal "volume" 0.25 (left (render 'effects 1) 0))

  (%audio-reset!)
  (effect-play! 'short)
  (effect-play! 'short)
  (test-equal "effects that overlap are summed" 1.0 (left (render 'effects 1) 0))
  (%audio-reset!)
  (for-each (lambda (i) (effect-play! 'short)) (iota 3))
  (test-equal "and clipped" 1.0 (left (render 'effects 1) 0))

  (%audio-reset!)
  (for-each (lambda (i) (effect-play! 'quiet)) (iota 9))
  (let ((bv (render 'effects 1000)))
    (test-assert "a ninth effect sounds at first"
      (< (abs (- (left bv 0) (* 9 0.0625))) 1e-3))
    (test-equal "but the oldest fades out, leaving eight" (* 8 0.0625) (left bv 500)))

  (test-assert "a file at 44.1 kHz is resampled to 48 kHz"
    (< (abs (- (sample-duration 'mono44) 1)) 1/100))
  (%audio-reset!)
  (effect-play! 'mono44)
  (test-assert "and a mono file plays on both sides"
    (let ((bv (render 'effects 24000)))
      (and (< (abs (- (left bv 20000) 0.5)) 1e-3)
           (< (abs (- (right bv 20000) 0.5)) 1e-3))))
  (%audio-reset!)
  (effect-play! 'surround)
  (let ((bv (render 'effects 1000)))
    (test-assert "a file of more channels is mixed down: its centre on both sides"
      (< (abs (- (right bv 500) (* 0.5 (sqrt 1/2)))) 1e-3))
    (test-assert "and its first channel on the left"
      (< (abs (- (left bv 500) (+ 0.25 (* 0.5 (sqrt 1/2))))) 1e-3)))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Loops

  (%audio-reset!)
  (loop-start! 0 'ramp #:fade 0)
  (let ((bv (render 'ambient 250)))
    (test-equal "a loop repeats its sample"
      (map (lambda (k) (/ (1+ (modulo k 100)) 4096.)) '(0 99 100 205))
      (map (lambda (i) (left bv i)) '(0 99 100 205))))
  (test-assert "loop-playing?" (loop-playing? 0))
  (loop-stop! 0 #:fade (frames 48))
  (let ((bv (render 'ambient 100)))
    (test-equal "loop-stop! fades it out" '(0.0 0.0)
      (list (left bv 47) (left bv 60))))
  (test-assert "and then it is stopped" (not (loop-playing? 0)))
  (loop-start! 1 'ramp #:fade 0 #:volume 0.5)
  (test-equal "a loop's volume" (/ 0.5 4096) (left (render 'ambient 1) 0))
  (loop-volume! 1 1 #:ramp 0)
  (test-equal "can be changed" (/ 2 4096.) (left (render 'ambient 1) 0))
  (loop-start! 0 'short #:fade 0)
  (test-equal "two loops play at once" (+ 0.5 (/ 3 4096.)) (left (render 'ambient 1) 0))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Music

  (%audio-reset!)
  (let ((id (music-play! (file-source a-path) #:fade 0)))
    (%audio-feed)
    (let ((bv (render 'music 1200)))
      (test-equal "music plays a file, after fading in" '(0.25 0.25 0.0)
        (map (lambda (i) (left bv i)) '(240 999 1000))))
    (test-equal "and reports its start and end"
      `((audio-music-started ,id) (audio-music-ended ,id finished))
      (audio-take-events)))

  (%audio-reset!)
  (let* ((a (music-play! (file-source a-path) #:fade 0))
         (b (music-queue! (file-source b-path))))
    (%audio-feed)
    (let ((bv (render 'music 1600)))
      (test-equal "a queued source follows with no gap" '(0.25 0.5 0.5 0.0)
        (map (lambda (i) (left bv i)) '(999 1000 1499 1500))))
    (test-equal "with events for each"
      `((audio-music-started ,a) (audio-music-ended ,a finished)
        (audio-music-started ,b) (audio-music-ended ,b finished))
      (audio-take-events)))

  (%audio-reset!)
  (music-queue! (file-source b-path))
  (%audio-feed)
  (test-equal "a source queued with nothing playing plays at once" 0.5
    (left (render 'music 10) 0))

  (%audio-reset!)
  (let ((id (music-play! (file-source count-path #:start (frames 1000)) #:fade 0)))
    (%audio-feed)
    (test-equal "a source can start part way in" (/ 1260 4096.)
      (left (render 'music 300) 260))
    (test-equal "music-position" (cons id (frames 1300)) (music-position)))

  (%audio-reset!)
  (let ((id (music-play! (file-source long-path) #:fade 0)))
    (%audio-feed)
    (render 'music 300)
    (audio-take-events)
    (music-stop! #:fade (frames 480))
    (let ((bv (render 'music 600)))
      (test-assert "music-stop! fades out"
        (and (< 0.49 (left bv 0) 0.5) (near? (left bv 239) 0.25)))
      (test-equal "to silence" '(0.0 0.0) (list (left bv 479) (left bv 550))))
    (test-equal "and reports the stop" `((audio-music-ended ,id stopped))
      (audio-take-events))
    (test-equal "after which nothing is playing" #f (music-position)))

  (%audio-reset!)
  (let ((old (music-play! (file-source long-path) #:fade 0)))
    (%audio-feed)
    (render 'music 300)
    (let ((new (music-play! (file-source a-path) #:fade (frames 480))))
      (%audio-feed)
      (let ((bv (render 'music 1100)))
        (test-assert "playing another source fades the first out, then the new one in"
          (near-list? '(0.0 0.125 0.25)
                      (list (left bv 479) (left bv 719) (left bv 1000)))))
      (test-equal "with events"
        `((audio-music-started ,old) (audio-music-ended ,old stopped)
          (audio-music-started ,new))
        (audio-take-events))))

  (%audio-reset!)
  (let* ((a (music-play! (file-source a-path) #:fade 0))
         (b (music-queue! (file-source b-path))))
    (%audio-feed)
    (render 'music 100)
    (let ((now (music-skip! #:fade 0)))
      (%audio-feed)
      (test-equal "music-skip! cuts to the queued source" 0.5
        (left (render 'music 600) 490))
      (test-equal "and reports the skip"
        `((audio-music-started ,a) (audio-music-ended ,a skipped)
          (audio-music-started ,now))
        (audio-take-events))))
  (test-equal "with nothing queued, it stops" #f (music-skip! #:fade 0))

  (%audio-reset!)
  (let ((id (music-play! (file-source (string-append dir "/no-such-file.wav")))))
    (%audio-feed)
    (render 'music 10)
    (test-equal "a file that cannot be played is reported"
      `((audio-music-ended ,id failed))
      (audio-take-events)))

  (%audio-reset!)
  (music-play! (file-source long-path) #:fade 0)
  (music-volume! 0.5 #:ramp 0)
  (%audio-feed)
  (test-equal "music-volume!" 0.25 (left (render 'music 300) 290))

  ;; The ring buffer holds 4 seconds, so a 6-second file wraps round it.
  (%audio-reset!)
  (music-play! (file-source wrap-path) #:fade 0)
  (let loop ((done 0) (wrong 0))
    (if (< done (* 6 48000))
        (begin
          (%audio-feed)
          (let ((bv (render 'music 48000)))
            (loop (+ done 48000)
                  (+ wrong
                     (count (lambda (i)
                              (let ((g (+ done i)))
                                (and (>= g 240)
                                     (not (near? (left bv i)
                                                 (/ (modulo g 4096) 4096.))))))
                            (iota 48000))))))
        (test-equal "a file longer than the ring buffer plays whole" 0 wrong)))
  (test-equal "without underruns" 0 (%audio-underruns 'music))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Voice

  (%audio-reset!)
  (music-play! (file-source long-path) #:fade 0)
  (let ((voice (voice-play! (file-source a-path) #:duck 0.5 #:duck-ramp (frames 100)
                            #:fade 0)))
    (%audio-feed)
    (render 'voice 10)
    (test-equal "a voice ducks the music while it plays" 0.25
      (left (render 'music 400) 300))
    (render 'voice 1200)
    (test-equal "and lets it back up when it ends" 0.5
      (left (render 'music 300) 150))
    (test-equal "the voice's events"
      `((audio-voice-started ,voice) (audio-voice-ended ,voice finished))
      (filter (lambda (e) (memq (car e) '(audio-voice-started audio-voice-ended)))
              (audio-take-events))))

  (%audio-reset!)
  (let ((voice (voice-play! a-path #:duck 1 #:fade 0)))
    (%audio-feed)
    (render 'voice 300)
    (voice-stop! #:fade 0)
    (render 'voice 300)
    (test-equal "voice-stop!"
      `((audio-voice-started ,voice) (audio-voice-ended ,voice stopped))
      (audio-take-events)))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; The engine's procedures check their arguments

  (let ((note! (@@ (pip-tui audio) %tune-note!))
        (tune ((@@ (pip-tui audio) %tune-new)))
        (ok '(0.01 0.05 0.2 0.05 440 440 440 440 1 0.7 0.5 0 #f)))
    (define (with i v) (append (list-head ok i) (list v) (list-tail ok (1+ i))))
    (test-assert "a note with good parameters is added" (note! tune 0 0 ok))
    (test-error "a note's parameters are 13" #t (note! tune 0 0 (list-head ok 12)))
    (test-error "and a proper list" #t (note! tune 0 0 (apply cons* ok)))
    (test-error "a stage is not negative" #t (note! tune 0 0 (with 0 -0.1)))
    (test-error "nor NaN" #t (note! tune 0 0 (with 1 +nan.0)))
    (test-error "nor infinite" #t (note! tune 0 0 (with 2 +inf.0)))
    (test-error "a frequency is not negative" #t (note! tune 0 0 (with 4 -1)))
    (test-error "a level is at most 1" #t (note! tune 0 0 (with 8 1.5)))
    (test-error "the duty is at most 1" #t (note! tune 0 0 (with 10 2)))
    (test-error "the wave is 0 or 1" #t (note! tune 0 0 (with 11 2)))
    (test-error "a parameter is a number" #t (note! tune 0 0 (with 3 'x)))
    (test-error "the voice is 0 to 7" #t (note! tune 8 0 ok))
    (test-error "the start is not negative" #t (note! tune 0 -1 ok))
    (test-error "a commit point is not negative" #t
      ((@@ (pip-tui audio) %tune-commit!) tune -1))
    (test-error "nor an end" #t ((@@ (pip-tui audio) %tune-end!) tune -1))
    (test-error "a tune is a tune" #t (note! 'tune 0 0 ok)))
  (test-error "a count of frames to render is not negative" #t
    (%audio-render 'music -1))
  (test-assert "an effect with good arguments plays"
    (begin ((@@ (pip-tui audio) %effect-play) ((@@ (pip-tui audio) sample-ref) 'short "t") -1 1 0.5) #t))
  (test-error "an effect's volume is not negative" #t
    ((@@ (pip-tui audio) %effect-play) ((@@ (pip-tui audio) sample-ref) 'short "t") -1 -0.5 0))
  (test-error "its pan is from -1 to 1" #t
    ((@@ (pip-tui audio) %effect-play) ((@@ (pip-tui audio) sample-ref) 'short "t") -1 1 1.5))
  (test-error "a volume is not NaN" #t
    ((@@ (pip-tui audio) %player-volume) 'music +nan.0 0))
  (test-error "a fade is not negative" #t
    ((@@ (pip-tui audio) %loop-stop) 0 -10))
  (test-error "the music's level while a voice plays is at most 1" #t
    ((@@ (pip-tui audio) %voice-duck) 2 0))
  (test-error "a file name has no NUL" #t
    ((@@ (pip-tui audio) %sample-load) (string-append short-path "\x00.x")))
  (test-error "a start is not negative" #t
    ((@@ (pip-tui audio) %player-play) 'music short-path -1 0))
  (test-error "a command's arguments have no NUL" #t
    ((@@ (pip-tui audio) %player-play) 'music '("true" "a\x00b") 0 0))
  (test-error "and are strings" #t
    ((@@ (pip-tui audio) %player-queue) 'music '("true" 1) 0))
  (test-error "a source is a file name, a tune or a command" #t
    ((@@ (pip-tui audio) %player-play) 'music 42 0 0)))

;; The public procedures check their arguments, with or without the
;; engine, whose stand-ins check nothing.
(let ((key (lambda (thunk)
             (catch #t (lambda () (thunk) 'no-error)
               (lambda (k . args) k))))
      (t (make-tune)))
  (test-equal "music-play! takes a source" 'wrong-type-arg
    (key (lambda () (music-play! "song.ogg"))))
  (test-equal "music-queue! too" 'wrong-type-arg
    (key (lambda () (music-queue! 42))))
  (test-equal "a fade is not negative" 'out-of-range
    (key (lambda () (music-stop! #:fade -1))))
  (test-equal "nor NaN" 'wrong-type-arg
    (key (lambda () (music-skip! #:fade +nan.0))))
  (test-equal "a sample is named by a symbol" 'wrong-type-arg
    (key (lambda () (sample-render! "click" t))))
  (test-equal "a click's volume is checked when it is attached" 'out-of-range
    (key (lambda () (keyclick-attach! #:volume -1 #:hook (make-hook 1)))))
  (test-assert "and nothing is attached" (not (keyclick-attached?)))
  (test-equal "a click's pan is from -1 to 1" 'out-of-range
    (key (lambda () (tabclick-attach! #:pan 2 #:hook (make-hook 1)))))
  (test-equal "a note is added to a tune" 'wrong-type-arg
    (key (lambda () (tune-note! 'tune 0 0))))
  (test-equal "at a time not negative" 'out-of-range
    (key (lambda () (tune-note! t 0 -1))))
  (test-equal "with four frequencies to slide between" 'wrong-type-arg
    (key (lambda () (tune-note! t 0 0 #:freqs '(440 220)))))
  (test-equal "a pitch is a symbol" 'wrong-type-arg
    (key (lambda () (pitch->frequency "a4"))))
  (test-equal "a file source's start is not negative" 'out-of-range
    (key (lambda () (file-source "a.ogg" #:start -2))))
  (test-equal "a command's arguments are strings" 'wrong-type-arg
    (key (lambda () (command-source "cat" 1))))
  (test-equal "a loop slot is 0 or 1" 'out-of-range
    (key (lambda () (loop-stop! 2))))
  (test-equal "the music under a voice is lowered to from 0 to 1" 'out-of-range
    (key (lambda () (voice-play! "a.wav" #:duck 2)))))

(if (audio-available?)
    (run-tests)
    (begin
      (test-skip 1)
      (test-assert "the audio engine is not built" #f)))

(when (file-exists? dir)
  (for-each (lambda (f) (delete-file (string-append dir "/" f)))
            (filter (lambda (f) (not (member f '("." ".."))))
                    (let ((d (opendir dir)))
                      (let loop ((acc '()))
                        (let ((e (readdir d)))
                          (if (eof-object? e)
                              (begin (closedir d) acc)
                              (loop (cons e acc))))))))
  (rmdir dir))

(test-end "audio-engine")
