;;; Tests of command sources, and of streams through ffmpeg, with the
;;; audio engine driven by hand.  They need the piptui-audio extension;
;;; the tests of stream-source also need ffmpeg.  A command runs on its
;;; own, so the tests wait for its frames.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (rnrs bytevectors)
             (rnrs io ports)
             (pip-tui audio)
             (pip-tui radio))

(test-begin "command-source")

(define cs-dir
  (let ((d (string-append (or (getenv "TMPDIR") "/tmp")
                          "/pip-tui-command-" (number->string (getpid)))))
    (unless (file-exists? d) (mkdir d))
    d))

(define (cs-raw name n proc)
  "Write NAME, N raw frames of native 32-bit floats, where (PROC FRAME)
gives both samples of each.  Return its path."
  (let ((bv (make-bytevector (* 8 n)))
        (path (string-append cs-dir "/" name)))
    (do ((f 0 (1+ f))) ((= f n))
      (bytevector-ieee-single-native-set! bv (* 8 f) (proc f))
      (bytevector-ieee-single-native-set! bv (+ 4 (* 8 f)) (proc f)))
    (call-with-output-file path (lambda (port) (put-bytevector port bv)) #:binary #t)
    path))

(define (cs-wav name n level)
  "Write NAME, a 44.1 kHz stereo WAV of N frames at LEVEL, for ffmpeg.
Stereo, since ffmpeg spreads mono at -3 dB."
  (let* ((path (string-append cs-dir "/" name))
         (bv (make-bytevector (+ 44 (* 4 n)) 0)))
    (define (u32! i v) (bytevector-u32-set! bv i v (endianness little)))
    (define (u16! i v) (bytevector-u16-set! bv i v (endianness little)))
    (bytevector-copy! (string->utf8 "RIFFxxxxWAVEfmt ") 0 bv 0 16)
    (u32! 4 (+ 36 (* 4 n)))
    (u32! 16 16) (u16! 20 1) (u16! 22 2) (u32! 24 44100) (u32! 28 176400)
    (u16! 32 4) (u16! 34 16)
    (bytevector-copy! (string->utf8 "data") 0 bv 36 4)
    (u32! 40 (* 4 n))
    (do ((i 0 (1+ i))) ((= i (* 2 n)))
      (bytevector-s16-set! bv (+ 44 (* 2 i)) (inexact->exact (round (* 32768 level)))
                           (endianness little)))
    (call-with-output-file path (lambda (port) (put-bytevector port bv)) #:binary #t)
    path))

(define (cs-left bv i) (bytevector-ieee-single-native-ref bv (* 8 i)))

(define (cs-wait-feed seconds)
  "Feed the engine for SECONDS, as the feeder thread would, while a
command writes."
  (let loop ((left (* seconds 100)))
    (when (> left 0)
      (%audio-feed)
      (usleep 10000)
      (loop (1- left)))))

(define (cs-events-until done? seconds)
  (let loop ((left (* seconds 100)) (acc '()))
    (let ((acc (append acc (audio-take-events))))
      (if (or (done? acc) (<= left 0))
          acc
          (begin (%audio-feed) (%audio-render 'music 480) (usleep 10000)
                 (loop (1- left) acc))))))

(define (run-tests)
  (define half (cs-raw "half.raw" 4800 (lambda (f) 0.5)))
  (define ramp (cs-raw "ramp.raw" 4800 (lambda (f) (/ f 8192))))

  (%audio-reset!)
  (let ((id (music-play! (command-source "cat" half) #:fade 0)))
    (cs-wait-feed 0.3)
    (let ((bv (%audio-render 'music 5000)))
      (test-equal "a command's frames are heard" 0.5 (cs-left bv 1000))
      (test-equal "to its last" 0.5 (cs-left bv 4799))
      (test-equal "then silence" 0.0 (cs-left bv 4900)))
    (test-equal "it starts, and finishes when the command ends"
      `((audio-music-started ,id) (audio-music-ended ,id finished))
      (audio-take-events)))

  (%audio-reset!)
  (music-play! (source-from (command-source "cat" ramp) 1/48) #:fade 0)
  (cs-wait-feed 0.3)
  (test-equal "a command started part way throws away its first frames"
    (/ 1500 8192.) (cs-left (%audio-render 'music 1000) 500))

  (%audio-reset!)
  (let ((id (music-play! (command-source "true") #:fade 0)))
    (test-equal "a command that writes nothing fails, without starting"
      `((audio-music-ended ,id failed))
      (cs-events-until pair? 3)))

  (%audio-reset!)
  (let ((id (music-play! (command-source "pip-tui-no-such-program") #:fade 0)))
    (%audio-feed)
    (%audio-render 'music 10)
    (test-equal "so does one that is not there"
      `((audio-music-ended ,id failed))
      (audio-take-events)))

  ;; A command that would run for ever is killed when stopped; the test
  ;; would hang if it were waited for instead.
  (%audio-reset!)
  (let ((id (music-play! (command-source "cat" "/dev/zero") #:fade 0)))
    (cs-wait-feed 0.1)
    (%audio-render 'music 1000)
    (music-stop! #:fade 0)
    (%audio-feed)
    (%audio-render 'music 1000)
    (test-equal "a command is killed when stopped"
      `((audio-music-started ,id) (audio-music-ended ,id stopped))
      (audio-take-events)))

  (%audio-reset!)
  (let* ((a (music-play! (command-source "cat" half) #:fade 0))
         (b (music-queue! (command-source "cat" ramp))))
    (cs-wait-feed 0.3)
    (let ((bv (%audio-render 'music 9600)))
      (test-equal "commands play one after another, with no gap"
        (list 0.5 0.0 (/ 100 8192.))
        (list (cs-left bv 4799) (cs-left bv 4800) (cs-left bv 4900))))
    (test-equal "with their events"
      `((audio-music-started ,a) (audio-music-ended ,a finished)
        (audio-music-started ,b))
      (audio-take-events)))

  (test-equal "a command has no length" #f
    (source-duration (command-source "cat" half)))

  (let ((st (make-station "Streams" (list "http://example.com/a.ogg" half))))
    (test-equal "a resume station keeps a stream" 1 (length (station-songs st)))
    (test-equal "and has no length" #f (station-length st)))
  (test-equal "a live station leaves a stream out" '()
    (station-songs (make-station "L" (list "http://example.com/a.ogg") #:mode 'live)))

  (if (not (ffmpeg-available?))
      (begin
        (test-skip 2)
        (test-assert "stream-source plays through ffmpeg" #f)
        (test-assert "and resamples" #f))
      (let* ((wav (cs-wav "q.wav" 44100 0.25))
             (id (begin (%audio-reset!)
                        (music-play! (stream-source wav) #:fade 0))))
        (cs-wait-feed 1)
        (let ((bv (%audio-render 'music 48000)))
          (test-assert "stream-source plays through ffmpeg"
            (< (abs (- 0.25 (cs-left bv 20000))) 1e-3))
          (test-assert "and resamples"
            (and (< (abs (- 0.25 (cs-left bv 47000))) 1e-2)
                 (equal? `((audio-music-started ,id))
                         (audio-take-events)))))))

  (%audio-reset!))

(if (audio-available?)
    (run-tests)
    (begin
      (test-skip 1)
      (test-assert "the audio engine is not built" #f)))

(for-each (lambda (f)
            (let ((p (string-append cs-dir "/" f)))
              (when (file-exists? p) (delete-file p))))
          '("half.raw" "ramp.raw" "q.wav"))
(rmdir cs-dir)

(test-end "command-source")
