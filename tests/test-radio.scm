;;; Tests of (pip-tui radio), with the audio engine driven by hand and a
;;; clock that the tests set.  They need the piptui-audio extension, and
;;; are skipped without it.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
             (rnrs io ports)
             (pip-tui audio)
             (pip-tui radio))

(test-begin "radio")

(define dir
  (let ((d (string-append (or (getenv "TMPDIR") "/tmp")
                          "/pip-tui-radio-" (number->string (getpid)))))
    (unless (file-exists? d) (mkdir d))
    d))

(define (write-wav name n level)
  "Write NAME, N frames of mono 16-bit samples of LEVEL at 48 kHz, and
return its path."
  (let* ((path (string-append dir "/" name))
         (bv (make-bytevector (+ 44 (* 2 n)) 0)))
    (define (u32! i v) (bytevector-u32-set! bv i v (endianness little)))
    (define (u16! i v) (bytevector-u16-set! bv i v (endianness little)))
    (bytevector-copy! (string->utf8 "RIFFxxxxWAVEfmt ") 0 bv 0 16)
    (u32! 4 (+ 36 (* 2 n)))
    (u32! 16 16)
    (u16! 20 1)
    (u16! 22 1)
    (u32! 24 48000)
    (u32! 28 96000)
    (u16! 32 2)
    (u16! 34 16)
    (bytevector-copy! (string->utf8 "data") 0 bv 36 4)
    (u32! 40 (* 2 n))
    (do ((f 0 (1+ f))) ((= f n))
      (bytevector-s16-set! bv (+ 44 (* 2 f))
                           (inexact->exact (round (* 32768 level)))
                           (endianness little)))
    (call-with-output-file path
      (lambda (port) (put-bytevector port bv))
      #:binary #t)
    path))

;; The playlist: 0.1 s at 0.5, 0.05 s at 0.25 and 0.025 s at 0.125,
;; 0.175 s in all.
(define s0 (write-wav "s0.wav" 4800 0.5))
(define s1 (write-wav "s1.wav" 2400 0.25))
(define s2 (write-wav "s2.wav" 1200 0.125))
(define missing (string-append dir "/missing.wav"))
;; Static: 0.05 s at 1/16.
(define st-wav (write-wav "st.wav" 2400 0.0625))
(define playlist-length 7/40)

(define radio-now 0)
(define (radio-clock) radio-now)

(define (left bv i) (bytevector-ieee-single-native-ref bv (* 8 i)))

(define (levels n)
  "Play N frames of music in steps of 100, taking events as a main loop
would, with the clock keeping time.  Return the levels heard, each
once, leaving out the steps of fades."
  (let loop ((left-to-play n) (acc '()))
    (if (<= left-to-play 0)
        (reverse acc)
        (let ((bv (%audio-render 'music 100)))
          (set! radio-now (+ radio-now 100/48000))
          (audio-take-events)
          (%audio-feed)
          (let ((v (left bv 50)))
            (loop (- left-to-play 100)
                  (if (or (not (memv v '(0.0 0.0625 0.125 0.25 0.5)))
                          (and (pair? acc) (= v (car acc))))
                      acc
                      (cons v acc))))))))

(define (near-place? a b)
  (and a b (= (car a) (car b)) (< (abs (- (cdr a) (cdr b))) 1/1000)))

(define (fresh!)
  (radio-off! #:fade 0)
  (%audio-reset!)
  (audio-take-events))

(define (run-tests)
  (test-equal "sound-file-duration" 1/10 (sound-file-duration s0))
  (test-equal "of a file that is not there" #f (sound-file-duration missing))

  (let ((st (make-station "Test" (list s0 missing s1 s2) #:mode 'live #:clock radio-clock)))
    (test-equal "a song that cannot be read is left out" (list s0 s1 s2)
      (station-songs st))
    (test-equal "station-length" playlist-length (station-length st))

    (set! radio-now 0)
    (test-equal "a live station starts at its epoch" '(0 . 0) (station-place st))
    (set! radio-now 3/25)
    (test-equal "and goes on with the clock" '(1 . 1/50) (station-place st))
    (set! radio-now (+ (* playlist-length 1000) 4/25))
    (test-equal "round the playlist" '(2 . 1/100) (station-place st))
    (set! radio-now (+ (* playlist-length 123456789) 13/100))
    (test-equal "however many times" '(1 . 3/100) (station-place st))
    (set! radio-now (+ (* playlist-length 123456789) 0.13))
    (test-assert "with an inexact clock too"
      (near-place? '(1 . 3/100) (station-place st))))

  (test-equal "the epoch counts" '(0 . 0)
    (station-place (make-station "E" (list s0 s1) #:mode 'live #:epoch 5
                                 #:clock (lambda () 5))))
  (test-equal "a resume station starts at its first song" '(0 . 0)
    (station-place (make-station "R" (list s0 s1))))
  (test-equal "a station of no songs has no place" #f
    (station-place (make-station "N" (list missing))))
  (test-error "the mode is checked" #t (make-station "M" (list s0) #:mode 'loud))
  (test-error "the songs are a list" #t (make-station "M" s0))
  (test-error "the clock is a procedure" #t (make-station "M" (list s0) #:clock 5))

  ;; Tuned in 1000 times round the playlist, 0.02 s into song 1: the
  ;; rest of song 1, then song 2, then round to song 0.
  (fresh!)
  (let ((st (make-station "Live" (list s0 s1 s2) #:mode 'live #:clock radio-clock)))
    (set! radio-now (+ (* playlist-length 1000) 3/25))
    (radio-tune! st #:fade 0)
    (test-eq "radio-station" st (radio-station))
    (%audio-feed)
    (test-equal "a live station plays from its place, and on round"
      '(0.25 0.125 0.5)
      (levels 3000))

    ;; Song 0 plays and song 1 is queued.  Now the events are not taken
    ;; while songs 0 and 1 play out, so song 2 is never queued, and the
    ;; music stops.  Much later, by the clock, the events are taken.
    (%audio-render 'music 10000)
    (test-equal "the music stops if the events are not taken" 0.0
      (left (%audio-render 'music 100) 50))
    (set! radio-now (+ (* playlist-length 5000000) 1/20))
    (audio-take-events)
    (test-assert "when they are, a live station plays from its place"
      (near-place? '(0 . 1/20) (station-place st)))
    (%audio-feed)
    (test-equal "which is heard" '(0.5 0.25) (levels 3000))

    (radio-skip! #:fade 0)
    (test-equal "radio-skip! moves a live station on to its next song"
      2 (car (station-place st)))
    (test-assert "which starts radio-now" (< (cdr (station-place st)) 1/1000))
    (set! radio-now (+ radio-now 1/100))
    (test-assert "and its timeline goes on from there"
      (near-place? '(2 . 1/100) (station-place st)))
    (%audio-feed)
    (test-assert "the next song is heard" (memv 0.125 (levels 600))))

  ;; Resume stations keep their place while tuned elsewhere.
  (fresh!)
  (let ((a (make-station "A" (list s0 s1 s2)))
        (b (make-station "B" (list s2 s1 s0))))
    (radio-tune! a #:fade 0)
    (%audio-feed)
    (levels 2000)
    (radio-tune! b #:fade 0)
    (test-assert "a resume station saves its place when tuned away"
      (near-place? '(0 . 1/24) (station-place a)))
    (%audio-feed)
    (test-assert "the other station plays" (memv 0.125 (levels 600)))
    (radio-tune! a #:fade 0)
    (%audio-feed)
    (test-equal "and the first one resumes" '(0.5 0.25 0.125 0.5) (levels 9000))
    (test-equal "resume stations go on round" 0 (car (station-place a)))
    (test-equal "radio-tune! takes a station, not #f" 'wrong-type-arg
      (catch #t (lambda () (radio-tune! #f)) (lambda (key . args) key)))
    (test-eq "and the radio stays tuned" a (radio-station))
    (radio-off! #:fade 0)
    (test-eq "radio-off!" #f (radio-station))
    (test-equal "keeps the place" 0 (car (station-place a))))

  ;; Static before a station.
  (test-equal "there is no static at first" #f (radio-static))
  (test-assert "the built-in static is about 0.6 s long"
    (let ((len (tune-length (static-tune)))) (< 1/2 len 7/10)))
  (test-error "static must have a known length" #t
    (radio-set-static! "http://example.com/stream"))
  (test-error "and be readable" #t (radio-set-static! missing))
  (radio-set-static! #t)
  (test-equal "radio-set-static! #t" #t (radio-static))

  (fresh!)
  (radio-set-static! st-wav)
  (test-equal "radio-static" st-wav (radio-static))
  (let ((a (make-station "A" (list s0 s1 s2)))
        (b (make-station "B" (list s2 s1 s0))))
    (radio-tune! a #:fade 0)
    (%audio-feed)
    (test-equal "turning the radio on plays static, then the station"
      '(0.0625 0.5) (levels 3000))
    (test-equal "the station's place is kept while static plays" 0
      (car (station-place a)))
    (radio-tune! b #:fade 0)
    (%audio-feed)
    (test-equal "so does changing station, with no gap"
      '(0.0625 0.125 0.25) (levels 4000))
    (radio-skip! #:fade 0)
    (%audio-feed)
    (test-equal "skipping a song plays no static" '(0.5) (levels 1000))
    (radio-tune! a #:fade 0 #:static #f)
    (%audio-feed)
    (test-equal "nor does #:static #f" '(0.5) (levels 1000))
    (radio-tune! b #:fade 0 #:static #t)
    (%audio-feed)
    (let ((bv (%audio-render 'music 24000)))
      (test-assert "#:static #t plays the built-in static, which is heard"
        (let loop ((i 0) (peak 0))
          (if (< i 24000)
              (loop (1+ i) (max peak (abs (left bv i))))
              (and (> peak 0.1)
                   ;; and is not station B's song
                   (not (= (left bv 12000) 0.125))))))))

  ;; A live station is joined where it will be when the static ends:
  ;; 0.05 s into song 0, so song 1 follows after 0.05 s of it.
  (fresh!)
  (set! radio-now 0)
  (let ((st (make-station "L" (list s0 s1 s2) #:mode 'live #:clock radio-clock)))
    (radio-tune! st #:fade 0)
    (%audio-feed)
    (test-equal "a live station is joined after the static"
      '(0.0625 0.5 0.25) (levels 5400)))
  (radio-set-static! #f)
  (fresh!))

(if (audio-available?)
    (run-tests)
    (begin
      (test-skip 1)
      (test-assert "the audio engine is not built" #f)))

(for-each (lambda (f)
            (let ((p (string-append dir "/" f)))
              (when (file-exists? p) (delete-file p))))
          '("s0.wav" "s1.wav" "s2.wav" "st.wav"))
(rmdir dir)

(test-end "radio")
