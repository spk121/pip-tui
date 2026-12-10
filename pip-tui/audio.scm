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
;;; (keyclick-attach!) makes each key and mouse press click, through
;;; the TUI main loop's input-hook, and (keyclick-detach!) stops it.
;;; (tabclick-attach!) and (tabclick-detach!) do the same for each
;;; change of a notebook's page, (typeclick-attach!) and
;;; (typeclick-detach!) for each character a tui-typewriter types, and
;;; (drivegrind-attach!) for a typewriter starting to type.
;;; (buttonhover-attach!) and (buttonclick-attach!) give buttons a
;;; sound for the pointer coming over them and for being pressed.
;;;
;;; Music and voice play sources, made with file-source; stream-source,
;;; which plays an online stream through ffmpeg, or command-source for
;;; any program that writes raw frames; or chiptune-source, from a tune
;;; of notes for the chiptune generator:
;;;
;;;   (music-play! (file-source "song.flac" #:start 30))
;;;   (music-queue! (file-source "next.ogg"))
;;;
;;;   (music-play! (stream-source "https://example.com/station.ogg"))
;;;
;;;   (define t (make-tune))
;;;   (tune-note! t 0 0 #:pitch 'c4 #:sustain 0.3)
;;;   (tune-note! t 1 0.5 #:pitch 'e4 #:wave 'sine)
;;;   (tune-end! t)
;;;   (music-play! (chiptune-source t))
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
  #:use-module (pip-tui typecheck)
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
            sample-render!
            sample-loaded?
            sample-duration

            effect-play!
            effect-time
            keyclick-attach!
            keyclick-detach!
            keyclick-attached?
            tabclick-attach!
            tabclick-detach!
            tabclick-attached?
            typeclick-attach!
            typeclick-detach!
            typeclick-attached?
            drivegrind-attach!
            drivegrind-detach!
            drivegrind-attached?
            buttonhover-attach!
            buttonhover-detach!
            buttonhover-attached?
            buttonclick-attach!
            buttonclick-detach!
            buttonclick-attached?

            loop-start!
            loop-stop!
            loop-volume!
            loop-playing?

            file-source
            file-source?
            file-source-path
            file-source-start
            command-source
            command-source?
            command-source-command
            stream-source
            ffmpeg-available?
            source-start
            source-duration
            source-from

            make-tune
            tune?
            tune-note!
            tune-commit!
            tune-end!
            tune-commit-point
            tune-length
            pitch->frequency
            chiptune-source
            chiptune-source?
            chiptune-source-tune
            chiptune-source-start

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
    (%sample-from-tune . ,(lambda (tune) tune))
    (%tune-new . ,(lambda () (list 'tune)))
    (%tune-note! . ,(lambda args #t))
    (%tune-commit! . ,(lambda args *unspecified*))
    (%tune-end! . ,(lambda args *unspecified*))
    (%tune-commit-point . ,(lambda (tune) 0))
    (%tune-length . ,(lambda (tune) #f))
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
(define %sample-from-tune (engine '%sample-from-tune))
(define %tune-new (engine '%tune-new))
(define %tune-note! (engine '%tune-note!))
(define %tune-commit! (engine '%tune-commit!))
(define %tune-end! (engine '%tune-end!))
(define %tune-commit-point (engine '%tune-commit-point))
(define %tune-length (engine '%tune-length))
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

;; Records used below; their predicates and accessors are macros.

(define-record-type <command-source>
  (make-command-source command start)
  command-source?
  (command command-source-command)      ; a list of strings
  (start command-source-start))

(define-record-type <chiptune-source>
  (make-chiptune-source tune start)
  chiptune-source?
  (tune chiptune-source-tune)
  (start chiptune-source-start))

(define-record-type <tune>
  (make-tune-record object end)
  tune?
  (object tune-object)
  (end tune-last-end set-tune-last-end!))  ; where its last note ends

(define (finite-real? x)
  (and (real? x) (not (nan? x)) (not (inf? x))))

(define (->frames seconds)
  (check-type #f finite-real? seconds "a finite real number")
  (inexact->exact (round (* seconds audio-rate))))

;; The checks of the public procedures.  The engine checks its
;; arguments too, but without the extension its stand-ins do not.

(define (check-seconds who x)
  (check-type who finite-real? x "a finite real number")
  (check-range who non-negative-real? x "0 or more"))

(define (check-volume who x)
  (check-type who finite-real? x "a finite real number")
  (check-range who non-negative-real? x "0 or more"))

(define (check-pan who x)
  (check-type who real? x "a real number")
  (check-range who (lambda (p) (<= -1 p 1)) x "from -1 to 1"))

(define (check-sample-name who x)
  (check-type who symbol? x "a symbol"))

(define (check-tune who x)
  (check-type who tune? x "a tune"))

(define (check-strings who x)
  (check-type who (lambda (l) (and (list? l) (and-map string? l))) x
              "a list of strings"))

(define (->seconds frames)
  (/ frames audio-rate))

(define (audio-open)
  "Connect the audio engine to the sound server.  Return ready, or
(failed MESSAGE) if it could not be connected, in which case the audio
procedures go on working silently."
  (%audio-open))

(define (audio-close)
  "Disconnect the audio engine from the sound server, stopping the music
and the voice."
  (%audio-close))

(define (audio-state)
  "Return closed, ready, or failed if the connection was lost."
  (%audio-state))

(define (audio-underflows stream)
  "Return how many times the sound server ran out of frames of STREAM,
one of music, voice, ambient and effects, since audio-open.  The music
and voice count only while a source is heard."
  (check-type "audio-underflows" (lambda (s) (memq s '(music voice ambient effects)))
              stream "one of music, voice, ambient and effects")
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
  (check-type "sound-file-duration" string? path "a string")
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
  (check-type "audio-idle-handler" (lambda (p) (or (not p) (procedure? p))) send
              "a procedure or #f")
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
  (check-sample-name "sample-load!" name)
  (check-type "sample-load!" string? path "a string")
  (hashq-set! samples name (%sample-load path)))

(define (sample-render! name tune)
  "Render the whole of TUNE, which must have an end, into memory as the
sample NAME, so that it can play as an effect or a loop."
  (check-sample-name "sample-render!" name)
  (check-tune "sample-render!" tune)
  (hashq-set! samples name (%sample-from-tune (tune-object tune))))

(define (sample-loaded? name)
  (and (hashq-ref samples name) #t))

(define (sample-ref name who)
  (check-sample-name who name)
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
  (when at
    (check-type "effect-play!" finite-real? at "a finite real number or #f"))
  (check-volume "effect-play!" volume)
  (check-pan "effect-play!" pan)
  (%effect-play (sample-ref name "effect-play!") (if at (->frames at) -1)
                volume pan))

(define (effect-time)
  "Return the effects clock, in seconds: the time of the next frame the
effects stream will play."
  (->seconds (%effects-time)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Key clicks and tab clicks

;; A sound on a hook: a procedure on the hook that plays a sample.
;; Each kind of sound, such as keyclick or tabclick, is on at most one hook at
;; a time; this holds (KIND HOOK . PROCEDURE) for those attached.
(define hook-sounds '())

(define (ui-hook module name)
  ;; A hook of a TUI module, resolved only when it is wanted, so that
  ;; this module loads without ncurses.
  (module-ref (resolve-interface module) name))

(define (render-tune! name . notes)
  ;; Render NOTES, each the arguments of tune-note! after the tune, as
  ;; the sample NAME.
  (let ((t (make-tune)))
    (for-each (lambda (n) (apply tune-note! t n)) notes)
    (tune-end! t)
    (sample-render! name t)))

(define (render-keyclick! name)
  ;; A short 5 kHz tick.
  (render-tune! name '(0 0 #:freq 5000 #:attack 0.01 #:decay 0.001 #:sustain 0.01
                         #:release 0.01 #:level 0.5 #:sustain-level 0.4)))

(define (render-tabclick! name)
  ;; A lower, heavier clunk: a falling square wave over a burst of
  ;; noise, like a dial turning a notch.
  (render-tune! name
                '(0 0 #:freqs (1600 700 500 500) #:attack 0.002 #:decay 0.03
                    #:sustain 0 #:release 0.02 #:level 0.5 #:sustain-level 0.3)
                '(1 0 #:freq 3000 #:noise #t #:attack 0.001 #:decay 0.015
                    #:sustain 0 #:release 0.01 #:level 0.4 #:sustain-level 0.2)))

(define (render-typeclick! name)
  ;; A tick shorter and drier than the keyclick, a relay clicking: a
  ;; burst of noise over a falling tone, gone in 15 ms, so that it can
  ;; sound fifty times a second without blurring.
  (render-tune! name
                '(0 0 #:freqs (3200 1800 1800 1800) #:attack 0.001 #:decay 0.006
                    #:sustain 0 #:release 0.006 #:level 0.4 #:sustain-level 0.2)
                '(1 0 #:freq 6000 #:noise #t #:attack 0.0005 #:decay 0.003
                    #:sustain 0 #:release 0.003 #:level 0.35 #:sustain-level 0.1)))

(define (render-drivegrind! name)
  ;; A disk drive finding its data, about 0.8 s: a motor spinning up
  ;; and down under a run of seeks, rasps of noise of uneven length at
  ;; uneven times, and the head's clicks.  The times come from a fixed
  ;; sequence, so the sound is the same every time.
  (let loop ((i 0) (t 0.06) (seed 7) (notes '()))
    (if (or (= i 18) (> t 0.7))
        (apply render-tune! name
               '(0 0 #:freqs (55 95 95 60) #:wave sine #:attack 0.08
                   #:decay 0.1 #:sustain 0.5 #:release 0.12
                   #:level 0.35 #:sustain-level 0.3)
               '(1 0 #:freqs (110 190 190 120) #:attack 0.08 #:decay 0.1
                   #:sustain 0.5 #:release 0.12 #:duty 0.3
                   #:level 0.06 #:sustain-level 0.05)
               (reverse notes))
        (let* ((seed (modulo (+ (* seed 1103) 12345) 32768))
               (r (/ seed 32768.0))
               (rasp (list (+ 2 (modulo i 3)) t #:noise #t
                           #:freq (+ 350 (* 900 r))
                           #:attack 0.002 #:decay (+ 0.012 (* 0.03 r))
                           #:sustain 0 #:release 0.008
                           #:level 0.3 #:sustain-level 0.2))
               (click (list 5 t #:noise #t #:freq 7000 #:attack 0.0005
                            #:decay 0.002 #:sustain 0 #:release 0.002
                            #:level 0.35 #:sustain-level 0.1)))
          (loop (1+ i) (+ t 0.015 (* 0.05 r)) seed (cons* click rasp notes))))))

(define (render-buttonhover! name)
  ;; A soft, high blip, quieter than a click.
  (render-tune! name '(0 0 #:freq 1400 #:wave sine #:attack 0.003 #:decay 0.03
                         #:sustain 0 #:release 0.01 #:level 0.3 #:sustain-level 0.1)))

(define (render-buttonclick! name)
  ;; A firm click: a falling square wave with a snap of noise.
  (render-tune! name
                '(0 0 #:freqs (900 400 250 250) #:attack 0.001 #:decay 0.025
                    #:sustain 0 #:release 0.015 #:level 0.5 #:sustain-level 0.3)
                '(1 0 #:freq 4000 #:noise #t #:attack 0.0005 #:decay 0.008
                    #:sustain 0 #:release 0.005 #:level 0.3 #:sustain-level 0.1)))

(define (hook-sound-attach! kind hook default-hook default-sample render
                            sample volume pan who)
  ;; Checked now, not when the hook runs, in the middle of the main loop.
  (check-sample-name who sample)
  (check-volume who volume)
  (check-pan who pan)
  (check-type who (lambda (h) (or (not h) (hook? h))) hook "a hook or #f")
  (hook-sound-detach! kind)
  (unless (sample-loaded? sample)
    (if (eq? sample default-sample)
        (render sample)
        (sample-ref sample who)))
  (let ((hook (or hook (default-hook)))
        (proc (lambda args (effect-play! sample #:volume volume #:pan pan))))
    (add-hook! hook proc)
    (set! hook-sounds (acons kind (cons hook proc) hook-sounds))))

(define (hook-sound-detach! kind)
  (let ((entry (assq kind hook-sounds)))
    (when entry
      (remove-hook! (cadr entry) (cddr entry))
      (set! hook-sounds (filter (lambda (e) (not (eq? (car e) kind))) hook-sounds)))))

(define* (keyclick-attach! #:key (sample 'keyclick) (volume 2) (pan 0) hook)
  "Make each key the user presses, and each mouse button press, play
the sample SAMPLE as an effect, at VOLUME and PAN as effect-play! takes
them.  The sample 'keyclick, if it is not loaded, is rendered as a
short tick.  The clicks come from HOOK, which defaults to the TUI main
loop's input-hook, so they sound for input that the main loop and
tui-form-run read.  A click attached before is detached first."
  (hook-sound-attach! 'keyclick hook
                      (lambda () (ui-hook '(pip-tui tui-action) 'input-hook))
                      'keyclick render-keyclick!
                      sample volume pan "keyclick-attach!"))

(define (keyclick-detach!)
  "Stop the clicks that keyclick-attach! started, if any."
  (hook-sound-detach! 'keyclick))

(define (keyclick-attached?)
  (and (assq 'keyclick hook-sounds) #t))

(define* (tabclick-attach! #:key (sample 'tabclick) (volume 1) (pan 0) hook)
  "Make each change of a notebook's page play the sample SAMPLE as an
effect, at VOLUME and PAN.  The sample 'tabclick, if it is not loaded,
is rendered as a short clunk.  The sound comes from HOOK, which
defaults to (pip-tui tui-notebook)'s notebook-change-hook, so it sounds
however the page changes: by key, by click, or by the program.  A
sound attached before is detached first."
  (hook-sound-attach! 'tabclick hook
                      (lambda () (ui-hook '(pip-tui tui-notebook) 'notebook-change-hook))
                      'tabclick render-tabclick!
                      sample volume pan "tabclick-attach!"))

(define (tabclick-detach!)
  "Stop the sound that tabclick-attach! started, if any."
  (hook-sound-detach! 'tabclick))

(define (tabclick-attached?)
  (and (assq 'tabclick hook-sounds) #t))

(define* (typeclick-attach! #:key (sample 'typeclick) (volume 1) (pan 0) hook)
  "Make each graphic character that a tui-typewriter types play the
sample SAMPLE as an effect, at VOLUME and PAN.  The sample 'typeclick,
if it is not loaded, is rendered as a short, dry tick.  The ticks come
from HOOK, which defaults to (pip-tui tui-typewriter)'s
typewriter-hook; that runs at most once for each idle event, so a
fast typewriter ticks at most a hundred times a second.  A sound
attached before is detached first."
  (hook-sound-attach! 'typeclick hook
                      (lambda () (ui-hook '(pip-tui tui-typewriter) 'typewriter-hook))
                      'typeclick render-typeclick!
                      sample volume pan "typeclick-attach!"))

(define (typeclick-detach!)
  "Stop the ticks that typeclick-attach! started, if any."
  (hook-sound-detach! 'typeclick))

(define (typeclick-attached?)
  (and (assq 'typeclick hook-sounds) #t))

(define* (drivegrind-attach! #:key (sample 'drivegrind) (volume 1) (pan 0) hook)
  "Make each tui-typewriter or tui-terminal that starts to type play
the sample SAMPLE as an effect, at VOLUME and PAN.  The sample
'drivegrind, if it is not loaded, is rendered as a disk drive seeking
for most of a second.  The sound comes from HOOK, which defaults to
(pip-tui tui-typewriter)'s typewriter-start-hook: it runs when typing
starts from the beginning of a text, or goes on after everything was
typed and more was added, but not when the text is shown all at once.
A sound attached before is detached first."
  (hook-sound-attach! 'drivegrind hook
                      (lambda () (ui-hook '(pip-tui tui-typewriter) 'typewriter-start-hook))
                      'drivegrind render-drivegrind!
                      sample volume pan "drivegrind-attach!"))

(define (drivegrind-detach!)
  "Stop the sound that drivegrind-attach! started, if any."
  (hook-sound-detach! 'drivegrind))

(define (drivegrind-attached?)
  (and (assq 'drivegrind hook-sounds) #t))

(define* (buttonhover-attach! #:key (sample 'buttonhover) (volume 1) (pan 0) hook)
  "Make the pointer coming over a tui-button play the sample SAMPLE as
an effect, at VOLUME and PAN.  The sample 'buttonhover, if it is not
loaded, is rendered as a soft blip.  The sound comes from HOOK, which
defaults to (pip-tui tui-button)'s button-hover-hook, so it is heard
only if the program asks for mouse movement and the terminal reports
it.  A sound attached before is detached first."
  (hook-sound-attach! 'buttonhover hook
                      (lambda () (ui-hook '(pip-tui tui-button) 'button-hover-hook))
                      'buttonhover render-buttonhover!
                      sample volume pan "buttonhover-attach!"))

(define (buttonhover-detach!)
  "Stop the sound that buttonhover-attach! started, if any."
  (hook-sound-detach! 'buttonhover))

(define (buttonhover-attached?)
  (and (assq 'buttonhover hook-sounds) #t))

(define* (buttonclick-attach! #:key (sample 'buttonclick) (volume 1) (pan 0) hook)
  "Make each press of a tui-button, by a key or a click, play the
sample SAMPLE as an effect, at VOLUME and PAN.  The sample
'buttonclick, if it is not loaded, is rendered as a firm click.  The
sound comes from HOOK, which defaults to (pip-tui tui-button)'s
button-press-hook, so the buttons of dialogs and text areas sound
too.  A sound attached before is detached first."
  (hook-sound-attach! 'buttonclick hook
                      (lambda () (ui-hook '(pip-tui tui-button) 'button-press-hook))
                      'buttonclick render-buttonclick!
                      sample volume pan "buttonclick-attach!"))

(define (buttonclick-detach!)
  "Stop the sound that buttonclick-attach! started, if any."
  (hook-sound-detach! 'buttonclick))

(define (buttonclick-attached?)
  (and (assq 'buttonclick hook-sounds) #t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Loops

(define (check-slot who slot)
  (check-type who exact-integer? slot "an exact integer")
  (check-range who (lambda (n) (<= 0 n 1)) slot "a loop slot, 0 or 1"))

(define* (loop-start! slot name #:key (fade 0.01) (volume 1))
  "Repeat the sample NAME in the loop slot SLOT, 0 or 1, fading in over
FADE seconds, until loop-stop!."
  (check-slot "loop-start!" slot)
  (check-seconds "loop-start!" fade)
  (check-volume "loop-start!" volume)
  (%loop-start slot (sample-ref name "loop-start!") volume (->frames fade)))

(define* (loop-stop! slot #:key (fade 0.01))
  "Fade out and stop the loop in SLOT."
  (check-slot "loop-stop!" slot)
  (check-seconds "loop-stop!" fade)
  (%loop-stop slot (->frames fade)))

(define* (loop-volume! slot volume #:key (ramp 0.01))
  (check-slot "loop-volume!" slot)
  (check-volume "loop-volume!" volume)
  (check-seconds "loop-volume!" ramp)
  (%loop-volume slot volume (->frames ramp)))

(define (loop-playing? slot)
  (check-slot "loop-playing?" slot)
  (%loop-playing? slot))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Sources

(define-record-type <file-source>
  (make-file-source path start)
  file-source?
  (path file-source-path)
  (start file-source-start))

(define (source? x)
  (or (file-source? x) (command-source? x) (chiptune-source? x)))

(define (check-source who x)
  (check-type who source? x "a source"))

(define* (file-source path #:key (start 0))
  "A sound file to play as music or voice, from START seconds in."
  (check-type "file-source" string? path "a string")
  (check-seconds "file-source" start)
  (make-file-source path start))

(define (command-source program . args)
  "A command to play as music or voice: PROGRAM, found on the PATH, with
ARGS, strings.  It must write raw frames to its standard output: 32-bit
floats in the machine's byte order, at 48 kHz, in stereo.  It starts
when it first writes, is reported as failed if it ends without writing,
and is killed when it is stopped."
  (check-type "command-source" string? program "a string")
  (check-strings "command-source" args)
  (make-command-source (cons program args) 0))

(define (ffmpeg-available?)
  "Return #t if ffmpeg is on the PATH, for stream-source."
  (and (search-path (parse-path (or (getenv "PATH") "")) "ffmpeg") #t))

(define* (stream-source url #:key (ffmpeg "ffmpeg") (options '()))
  "A command source that plays URL, an online stream such as an Icecast
station, or anything else ffmpeg reads, through ffmpeg.  ffmpeg deals
with the protocol, the codec and the resampling; with http and https it
reconnects when the connection drops.  OPTIONS are more options for
ffmpeg, put before the input.  ffmpeg spreads a mono stream over both
channels at -3 dB, where the engine plays a mono file at full level in
both."
  (check-type "stream-source" string? url "a string")
  (check-type "stream-source" string? ffmpeg "a string")
  (check-strings "stream-source" options)
  (let ((http? (or (string-prefix? "http://" url) (string-prefix? "https://" url))))
    (make-command-source
     (append (list ffmpeg "-nostdin" "-hide_banner" "-loglevel" "error")
             (if http?
                 '("-reconnect" "1" "-reconnect_streamed" "1"
                   "-reconnect_delay_max" "10")
                 '())
             options
             (list "-i" url "-vn" "-f"
                   (if (eq? (native-endianness) (endianness little)) "f32le" "f32be")
                   "-ar" "48000" "-ac" "2" "pipe:1"))
     0)))

(define (source-object source)
  ;; What the engine plays: a file name, a tune, or a command.
  (cond
   ((chiptune-source? source) (tune-object (chiptune-source-tune source)))
   ((command-source? source) (command-source-command source))
   (else (file-source-path source))))

(define (source-start source)
  (cond
   ((chiptune-source? source) (chiptune-source-start source))
   ((command-source? source) (command-source-start source))
   (else (file-source-start source))))

(define (source-duration source)
  "Return the length of SOURCE in seconds, from its start, or #f if it
is not known: a file whose header does not say, a tune with no end, or
a command."
  (check-source "source-duration" source)
  (let ((whole (cond
                ((chiptune-source? source) (tune-length (chiptune-source-tune source)))
                ((command-source? source) #f)
                (else (sound-file-duration (file-source-path source))))))
    (and whole (max 0 (- whole (source-start source))))))

(define (source-from source start)
  "The same file, tune or command as SOURCE, starting START seconds in.
A command's first START seconds are thrown away."
  (check-source "source-from" source)
  (check-seconds "source-from" start)
  (cond
   ((chiptune-source? source)
    (chiptune-source (chiptune-source-tune source) #:start start))
   ((command-source? source)
    (make-command-source (command-source-command source) start))
   (else (file-source (file-source-path source) #:start start))))

(define (play player source fade who)
  (check-source who source)
  (check-seconds who fade)
  (%player-play player (source-object source)
                (->frames (source-start source)) (->frames fade)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tunes: notes for the chiptune generator

(define (make-tune)
  "Make an empty tune for the chiptune generator: notes on 8 voices,
numbered from 0, timed in seconds from its start.  A tune plays as music
or voice through chiptune-source.  It is rendered up to its commit
point, and stops there until the point moves on: see tune-commit!."
  (make-tune-record (%tune-new) 0))

(define note-names
  '((c . 0) (d . 2) (e . 4) (f . 5) (g . 7) (a . 9) (b . 11)))

(define (pitch->frequency pitch)
  "Return the frequency in Hz of PITCH, a symbol such as a4, c#5 or bb3:
a note name, then # or s for sharp or b for flat, then an octave.  A4 is
440 Hz, in equal temperament."
  (check-type "pitch->frequency" symbol? pitch "a symbol")
  (let* ((s (string-downcase (symbol->string pitch)))
         (n (string-length s))
         (note (and (> n 1) (assq (string->symbol (substring s 0 1)) note-names)))
         (accidental (and note (> n 2)
                          (case (string-ref s 1)
                            ((#\# #\s) 1)
                            ((#\b) -1)
                            (else #f))))
         (octave (and note (string->number (substring s (if accidental 2 1))))))
    (unless (and note octave (exact-integer? octave))
      (scm-error 'wrong-type-arg "pitch->frequency" "not a pitch: ~S"
                 (list pitch) (list pitch)))
    (let ((semitones (+ (cdr note) (or accidental 0) (* 12 (- octave 4)) -9)))
      (* 440 (expt 2 (/ semitones 12.))))))

(define* (tune-note! tune voice time
                     #:key pitch freq freqs
                     (attack 0.01) (decay 0.05) (sustain 0.2) (release 0.05)
                     (level 1) (sustain-level 0.7) (duty 0.5) (wave 'square)
                     noise)
  "Add a note to TUNE on VOICE, from 0 to 7, starting TIME seconds into
the tune.  It cuts off the note before on its voice.  Its pitch is
PITCH, a symbol for pitch->frequency, or FREQ in Hz, 440 by default;
or FREQS, a list of four frequencies that it slides between: at its
start and at the ends of its attack, decay and release.  Its level
rises to LEVEL over ATTACK seconds, falls to SUSTAIN-LEVEL over DECAY,
holds for SUSTAIN and falls to nothing over RELEASE.  WAVE is square or
sine, with DUTY the share of each period that is high.  With NOISE, each
period is high or low at random, which makes drums and hisses.  It is
an error to add a note before the commit point."
  (check-tune "tune-note!" tune)
  (check-seconds "tune-note!" time)
  (for-each (lambda (x) (check-seconds "tune-note!" x))
            (list attack decay sustain release))
  (check-type "tune-note!"
              (lambda (f) (or (not f) (and (list? f) (= 4 (length f))
                                           (and-map finite-real? f))))
              freqs "a list of four frequencies")
  (let ((fs (cond (freqs freqs)
                  (pitch (make-list 4 (pitch->frequency pitch)))
                  (else (make-list 4 (or freq 440))))))
    (unless (memq wave '(square sine))
      (scm-error 'wrong-type-arg "tune-note!" "the wave is neither square nor sine: ~S"
                 (list wave) (list wave)))
    (unless (and (exact-integer? voice) (<= 0 voice 7))
      (scm-error 'out-of-range "tune-note!" "no voice ~S: they are 0 to 7"
                 (list voice) (list voice)))
    (unless (%tune-note! (tune-object tune) voice (->frames time)
                         (append (list attack decay sustain release)
                                 fs
                                 (list level sustain-level duty
                                       (if (eq? wave 'sine) 1 0)
                                       (and noise #t))))
      (scm-error 'misc-error "tune-note!"
                 "the note at ~S is before the tune's commit point or after its end"
                 (list time) #f))
    (set-tune-last-end! tune (max (tune-last-end tune)
                                  (+ time attack decay sustain release)))))

(define (tune-commit! tune time)
  "Promise that every note of TUNE before TIME seconds has been added,
so that it may be rendered up to there."
  (check-tune "tune-commit!" tune)
  (check-seconds "tune-commit!" time)
  (%tune-commit! (tune-object tune) (->frames time)))

(define* (tune-end! tune #:optional time)
  "End TUNE at TIME seconds, or where its last note ends.  No note can
be added after that."
  (check-tune "tune-end!" tune)
  (when time (check-seconds "tune-end!" time))
  (%tune-end! (tune-object tune) (->frames (or time (tune-last-end tune)))))

(define (tune-commit-point tune)
  (check-tune "tune-commit-point" tune)
  (->seconds (%tune-commit-point (tune-object tune))))

(define (tune-length tune)
  "Return where TUNE ends, in seconds, or #f if it has no end yet."
  (check-tune "tune-length" tune)
  (let ((n (%tune-length (tune-object tune))))
    (and n (->seconds n))))

(define* (chiptune-source tune #:key (start 0))
  "TUNE, to play as music or voice, from START seconds in."
  (check-tune "chiptune-source" tune)
  (check-seconds "chiptune-source" start)
  (make-chiptune-source tune start))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Music

(define* (music-play! source #:key (fade 0.01))
  "Play SOURCE as the music, fading out what was playing over FADE
seconds, and fading SOURCE in.  Return its id."
  (play 'music source fade "music-play!"))

(define (music-queue! source)
  "Play SOURCE when the current music ends, with no gap, or at once if
none is playing.  Return its id."
  (check-source "music-queue!" source)
  (%player-queue 'music (source-object source)
                 (->frames (source-start source))))

(define* (music-skip! #:key (fade 0.01))
  "Cut to the queued source, or stop if none is queued.  Return the id
of what now plays, or #f."
  (check-seconds "music-skip!" fade)
  (%player-skip 'music (->frames fade)))

(define* (music-stop! #:key (fade 0.01))
  (check-seconds "music-stop!" fade)
  (%player-stop 'music (->frames fade)))

(define (position player)
  (let ((p (%player-position player)))
    (and p (cons (car p) (->seconds (cdr p))))))

(define (music-position)
  "Return the id of the music playing and how far into it it is, in
seconds, as a pair, or #f if none is playing."
  (position 'music))

(define* (music-volume! volume #:key (ramp 0.01))
  (check-volume "music-volume!" volume)
  (check-seconds "music-volume!" ramp)
  (%player-volume 'music volume (->frames ramp)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Voice

(define* (voice-play! source #:key (duck 0.3) (duck-ramp 0.1) (fade 0.01))
  "Play SOURCE, a file source or a file name, as the voice, replacing
any voice playing.  While it plays, the music is lowered to DUCK, from
0 to 1, ramping over DUCK-RAMP seconds.  Return its id."
  (let ((source (if (string? source) (file-source source) source)))
    (check-source "voice-play!" source)
    (check-type "voice-play!" real? duck "a real number")
    (check-range "voice-play!" (lambda (d) (<= 0 d 1)) duck "from 0 to 1")
    (check-seconds "voice-play!" duck-ramp)
    (check-seconds "voice-play!" fade)
    (%voice-duck duck (->frames duck-ramp))
    (play 'voice source fade "voice-play!")))

(define* (voice-stop! #:key (fade 0.01))
  (check-seconds "voice-stop!" fade)
  (%player-stop 'voice (->frames fade)))

(define (voice-position)
  (position 'voice))
