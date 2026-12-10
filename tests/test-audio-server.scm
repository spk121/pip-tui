;;; Tests of the audio engine against a running sound server.  They
;;; are skipped without the piptui-audio extension, or when audio-open
;;; finds no server, so they mostly run on a desktop.
;;;
;;; A sink that has been idle may have rendered a second or two ahead,
;;; so these tests wait up to five seconds for the server's clock.

(use-modules (srfi srfi-64)
             (rnrs bytevectors)
             (rnrs io ports)
             (pip-tui audio))

(test-begin "audio-server")

(define dir
  (let ((d (string-append (or (getenv "TMPDIR") "/tmp")
                          "/pip-tui-audio-server-" (number->string (getpid)))))
    (unless (file-exists? d) (mkdir d))
    d))

(define (write-tone name n)
  "Write NAME, N frames of a mono 16-bit 440 Hz tone at 48 kHz, and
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
                           (inexact->exact
                            (round (* 8000 (sin (/ (* 2 3.14159265 440 f) 48000)))))
                           (endianness little)))
    (call-with-output-file path
      (lambda (port) (put-bytevector port bv))
      #:binary #t)
    path))

(define (wait-until done? seconds)
  "Call DONE? every 10 ms until it returns true, or SECONDS pass.
Return its last value."
  (let loop ((left (* seconds 100)))
    (or (done?)
        (and (> left 0)
             (begin (usleep 10000) (loop (1- left)))))))

(define (run-tests)
  (test-equal "audio-state is ready" 'ready (audio-state))

  (test-assert "the effects clock runs"
    (let ((t0 (effect-time)))
      (wait-until (lambda () (> (effect-time) (+ t0 1/10))) 5)))

  (test-assert "the test hooks refuse while the server drives the engine"
    (not (false-if-exception (%audio-render 'effects 10))))

  (audio-take-events)
  (let* ((song (write-tone "song.wav" 4800))
         (id (music-play! (file-source song) #:fade 0))
         (events '()))
    (wait-until (lambda ()
                  (set! events (append events (audio-take-events)))
                  (member `(audio-music-ended ,id finished) events))
                5)
    (test-equal "a song plays to its end"
      `((audio-music-started ,id) (audio-music-ended ,id finished))
      events)
    (test-equal "with no underruns" 0 (audio-underflows 'music)))

  (audio-close)
  (test-equal "audio-close closes" 'closed (audio-state)))

(cond
 ((not (audio-available?))
  (test-skip 1)
  (test-assert "the audio engine is not built" #f))
 ((not (eq? 'ready (audio-open)))
  (test-skip 1)
  (test-assert "there is no sound server" #f))
 (else
  (run-tests)))

(for-each (lambda (f)
            (let ((p (string-append dir "/" f)))
              (when (file-exists? p) (delete-file p))))
          '("song.wav"))
(rmdir dir)

(test-end "audio-server")
