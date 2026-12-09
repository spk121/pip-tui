;;; (pip-tui audio) -- music, voice, loops and sound effects

;;; This module drives pip-tui's audio engine, which PLAN.md's "Audio
;;; design" describes.  It plays four streams at once:
;;;
;;;   music     one source at a time, and one queued to follow it
;;;             with no gap
;;;   voice     one sound file, which lowers the music while it plays
;;;   ambient   two loop slots, each repeating a sample
;;;   effects   short samples, at once or at a given time, up to
;;;             eight at a time
;;;
;;; Times are in seconds.  Samples are loaded into memory by name:
;;;
;;;   (sample-load! 'click "click.wav")
;;;   (effect-play! 'click)
;;;   (effect-play! 'click #:at (+ (effect-time) 0.08))
;;;
;;; Music and voice play sources, made with file-source:
;;;
;;;   (music-play! (file-source "song.flac" #:start 30))
;;;   (music-queue! (file-source "next.ogg"))
;;;
;;; The engine reports what happens as events, which
;;; (audio-take-events) returns: (audio-music-started ID),
;;; (audio-music-ended ID REASON), (audio-voice-started ID) and
;;; (audio-voice-ended ID REASON), where REASON is finished, stopped,
;;; skipped or failed.  audio-event-hook is run with each event as it
;;; is taken, which is how (pip-tui radio) follows the music.
;;;
;;; (audio-open) connects the engine to the sound server, through
;;; PulseAudio, and (audio-close) disconnects it.  The audio runs on
;;; threads of its own, so the main loop need only deliver the
;;; engine's events, which the action from (audio-idle-handler) does:
;;;
;;;   (audio-open)
;;;   (action-map-add-action! amap (audio-idle-handler) #f)
;;;
;;; Without a sound server, or before audio-open, the procedures still
;;; work, silently.  The procedures starting with %audio drive the
;;; engine by hand instead, as a sound server would, which is how the
;;; tests check it: %audio-feed decodes, and %audio-render returns a
;;; stream's next frames as 32-bit floats, left and right.  They refuse
;;; while the engine is open.
;;;
;;; Without the extension, built when libsndfile and libsamplerate are
;;; installed, every procedure does nothing, and (audio-available?) is
;;; #f.  Without libpulse, the extension is built but audio-open
;;; fails.

(define-module (pip-tui audio)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-9)
  #:use-module (pip-tui action)
  #:use-module (pip-tui event)
  #:export (audio-available?
            audio-rate
            audio-open
            audio-close
            audio-state
            audio-underflows
            audio-take-events
            audio-event-hook
            audio-idle-handler
            sound-file-duration

            sample-load!
            sample-loaded?
            sample-duration

            effect-play!
            effect-time

            loop-start!
            loop-stop!
            loop-volume!
            loop-playing?

            file-source
            file-source?
            file-source-path
            file-source-start

            music-play!
            music-queue!
            music-skip!
            music-stop!
            music-position
            music-volume!

            voice-play!
            voice-stop!
            voice-position

            %audio-reset!
            %audio-feed
            %audio-render
            %audio-underruns))

(define %audio-loaded?
  (catch #t
    (lambda ()
      (load-extension "piptui-audio" "pip_audio_init")
      #t)
    (lambda args #f)))

(define (audio-available?)
  "Return #t if the audio engine is loaded, or #f if every audio
procedure does nothing."
  %audio-loaded?)

;; The extension defines the procedures named below in this module when
;; it loads.  Each is bound again here, to the extension's procedure or,
;; without the extension, to a stand-in that does nothing.
(define stand-ins
  `((%audio-rate . 48000)
    (%audio-open . ,(lambda () '(failed "pip-tui was built without the audio engine")))
    (%audio-close . ,(lambda () *unspecified*))
    (%audio-state . ,(lambda () 'closed))
    (%audio-underflows . ,(lambda (stream) 0))
    (%audio-reset! . ,(lambda () *unspecified*))
    (%audio-render . ,(lambda (stream n) (make-bytevector (* 8 n) 0)))
    (%audio-feed . ,(lambda () #f))
    (%audio-take-events . ,(lambda () '()))
    (%sample-load . ,(lambda (path) path))
    (%sample-frames . ,(lambda (s) 0))
    (%file-duration . ,(lambda (path) #f))
    (%effect-play . ,(lambda args *unspecified*))
    (%effects-time . ,(lambda () 0))
    (%loop-start . ,(lambda args *unspecified*))
    (%loop-stop . ,(lambda args *unspecified*))
    (%loop-volume . ,(lambda args *unspecified*))
    (%loop-playing? . ,(lambda (slot) #f))
    (%player-play . ,(lambda args #f))
    (%player-queue . ,(lambda args #f))
    (%player-skip . ,(lambda args #f))
    (%player-stop . ,(lambda args *unspecified*))
    (%player-volume . ,(lambda args *unspecified*))
    (%player-position . ,(lambda (player) #f))
    (%player-underruns . ,(lambda (player) 0))
    (%voice-duck . ,(lambda args *unspecified*))))

(define (engine name)
  (if %audio-loaded?
      (module-ref (current-module) name)
      (assq-ref stand-ins name)))

(define %audio-rate (engine '%audio-rate))
(define %audio-open (engine '%audio-open))
(define %audio-close (engine '%audio-close))
(define %audio-state (engine '%audio-state))
(define %audio-underflows-of (engine '%audio-underflows))
(define %audio-reset! (engine '%audio-reset!))
(define %audio-render (engine '%audio-render))
(define %audio-feed (engine '%audio-feed))
(define %audio-take-events (engine '%audio-take-events))
(define %sample-load (engine '%sample-load))
(define %sample-frames (engine '%sample-frames))
(define %file-duration (engine '%file-duration))
(define %effect-play (engine '%effect-play))
(define %effects-time (engine '%effects-time))
(define %loop-start (engine '%loop-start))
(define %loop-stop (engine '%loop-stop))
(define %loop-volume (engine '%loop-volume))
(define %loop-playing? (engine '%loop-playing?))
(define %player-play (engine '%player-play))
(define %player-queue (engine '%player-queue))
(define %player-skip (engine '%player-skip))
(define %player-stop (engine '%player-stop))
(define %player-volume (engine '%player-volume))
(define %player-position (engine '%player-position))
(define %player-underruns (engine '%player-underruns))
(define %voice-duck (engine '%voice-duck))

(define audio-rate %audio-rate)

(define (->frames seconds)
  (inexact->exact (round (* seconds audio-rate))))

(define (->seconds frames)
  (/ frames audio-rate))

(define (audio-open)
  "Connect the audio engine to the sound server.  Return ready, or
(failed MESSAGE) if it could not be connected, in which case the audio
procedures go on working silently."
  (%audio-open))

(define (audio-close)
  "Disconnect the audio engine from the sound server."
  (%audio-close))

(define (audio-state)
  "Return closed, ready, or failed if the connection was lost."
  (%audio-state))

(define (audio-underflows stream)
  "Return how many times the sound server ran out of frames of STREAM,
one of music, voice, ambient and effects, since audio-open.  The music
and voice count only while a source is heard."
  (%audio-underflows-of stream))

(define audio-event-hook
  ;; Run with each event as audio-take-events takes it, so that a
  ;; module such as (pip-tui radio) sees the events whoever takes them.
  (make-hook 1))

(define (audio-take-events)
  "Return the events that have happened since the last call, oldest
first, after running audio-event-hook with each."
  (let ((events (%audio-take-events)))
    (for-each (lambda (e) (run-hook audio-event-hook e)) events)
    events))

(define (sound-file-duration path)
  "Return the length of the sound file PATH in seconds, as an exact
number, from its header, or #f if it cannot be read or does not say."
  (%file-duration path))

(define (main-loop-send)
  ;; The TUI main loop's enqueue-symbolic-action, if it is loaded.
  (let ((iface (false-if-exception (resolve-interface '(pip-tui tui-action)))))
    (and iface (module-ref iface 'enqueue-symbolic-action))))

(define* (audio-idle-handler #:key send)
  "Return an action that, on idle events, passes each of the engine's
events to (SEND SYMBOL DATA).  SEND defaults to the TUI main loop's
enqueue-symbolic-action, so that (audio-music-ended 3 finished) becomes
a symbolic event like a widget's."
  (action-new "audio-idle" #t '()
              (lambda (target event state)
                (when (idle-event? event)
                  (let ((send (or send (main-loop-send))))
                    (for-each (lambda (e) (when send (send (car e) (cdr e))))
                              (audio-take-events))))
                #f)
              #f))

(define (%audio-underruns player)
  (%player-underruns player))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Samples

(define samples (make-hash-table))

(define (sample-load! name path)
  "Load the sound file PATH into memory as the sample NAME, a symbol,
replacing any sample of that name.  Any format libsndfile reads will
do; it is converted to 48 kHz stereo."
  (hashq-set! samples name (%sample-load path)))

(define (sample-loaded? name)
  (and (hashq-ref samples name) #t))

(define (sample-ref name who)
  (or (hashq-ref samples name)
      (scm-error 'misc-error who "no sample named ~S" (list name) #f)))

(define (sample-duration name)
  "Return the length of the sample NAME, in seconds."
  (->seconds (%sample-frames (sample-ref name "sample-duration"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Effects

(define* (effect-play! name #:key at (volume 1) (pan 0))
  "Play the sample NAME as an effect: at once, or at the time AT on the
effects clock, which effect-time gives.  An effect at a time further
ahead than the stream's latency starts on exactly that frame.  PAN is
from -1, left, to 1, right.  If eight effects are playing, the oldest
stops."
  (%effect-play (sample-ref name "effect-play!") (if at (->frames at) -1)
                volume pan))

(define (effect-time)
  "Return the effects clock, in seconds: the time of the next frame the
effects stream will play."
  (->seconds (%effects-time)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Loops

(define* (loop-start! slot name #:key (fade 0.01) (volume 1))
  "Repeat the sample NAME in the loop slot SLOT, 0 or 1, fading in over
FADE seconds, until loop-stop!."
  (%loop-start slot (sample-ref name "loop-start!") volume (->frames fade)))

(define* (loop-stop! slot #:key (fade 0.01))
  "Fade out and stop the loop in SLOT."
  (%loop-stop slot (->frames fade)))

(define* (loop-volume! slot volume #:key (ramp 0.01))
  (%loop-volume slot volume (->frames ramp)))

(define (loop-playing? slot)
  (%loop-playing? slot))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sources

(define-record-type <file-source>
  (make-file-source path start)
  file-source?
  (path file-source-path)
  (start file-source-start))

(define* (file-source path #:key (start 0))
  "A sound file to play as music or voice, from START seconds in."
  (make-file-source path start))

(define (play player source fade)
  (%player-play player (file-source-path source)
                (->frames (file-source-start source)) (->frames fade)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Music

(define* (music-play! source #:key (fade 0.01))
  "Play SOURCE as the music, fading out what was playing over FADE
seconds, and fading SOURCE in.  Return its id."
  (play 'music source fade))

(define (music-queue! source)
  "Play SOURCE when the current music ends, with no gap, or at once if
none is playing.  Return its id."
  (%player-queue 'music (file-source-path source)
                 (->frames (file-source-start source))))

(define* (music-skip! #:key (fade 0.01))
  "Cut to the queued source, or stop if none is queued.  Return the id
of what now plays, or #f."
  (%player-skip 'music (->frames fade)))

(define* (music-stop! #:key (fade 0.01))
  (%player-stop 'music (->frames fade)))

(define (position player)
  (let ((p (%player-position player)))
    (and p (cons (car p) (->seconds (cdr p))))))

(define (music-position)
  "Return the id of the music playing and how far into it it is, in
seconds, as a pair, or #f if none is playing."
  (position 'music))

(define* (music-volume! volume #:key (ramp 0.01))
  (%player-volume 'music volume (->frames ramp)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Voice

(define* (voice-play! source #:key (duck 0.3) (duck-ramp 0.1) (fade 0.01))
  "Play SOURCE, a file source or a file name, as the voice, replacing
any voice playing.  While it plays, the music is lowered to DUCK, from
0 to 1, ramping over DUCK-RAMP seconds.  Return its id."
  (%voice-duck duck (->frames duck-ramp))
  (play 'voice (if (string? source) (file-source source) source) fade))

(define* (voice-stop! #:key (fade 0.01))
  (%player-stop 'voice (->frames fade)))

(define (voice-position)
  (position 'voice))
