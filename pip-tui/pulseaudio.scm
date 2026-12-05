(define-module (pip-tui pulseaudio)
  #:use-module (system foreign)
  #:use-module (rnrs bytevectors)
  #:use-module (pip-tui action)
  #:use-module (pip-tui event)
  #:export (%audio-buffers
            audio-available?
            audio-iterate
            audio-state
            audio-finalize
            audio-is-finalized?
            audio-samples-written
            audio-update-time
            audio-time->index
            tone
            simple-tone
            noise
            simple-noise
            Beep
            pulseaudio-set-write-cb!
            pulseaudio-idle-handler))

;;; The procedures with names starting with % come from the C
;;; extension piptui-pulseaudio, which needs libpulse.  If the extension
;;; cannot be loaded, because it was not built or libpulse is missing,
;;; this module defines stand-ins that make no sound, so that programs
;;; still run, silently.  (audio-available?) says which happened.

(define %audio-loaded?
  (catch #t
    (lambda ()
      (load-extension "piptui-pulseaudio" "pip_pulseaudio_init")
      #t)
    (lambda args
      #f)))

(define (audio-available?)
  "Return #t if the PulseAudio extension is loaded, or #f if audio is
disabled and the audio procedures do nothing.  The extension can be
loaded while there is no sound server; see (audio-state)."
  %audio-loaded?)

(define (define-stub! name value)
  (module-define! (current-module) name value))

(unless %audio-loaded?
  (let ([finalized #f]
        [update-time (lambda ()
                       (let ([t (gettimeofday)])
                         (+ (car t) (/ (cdr t) 1e6))))])
    (define-stub! '%audio-buffers
      (list->vector (map (lambda (i) (make-bytevector 0)) (iota 16))))
    (define-stub! '%audio-write-cb #f)
    (define-stub! '%audio-sample-rate 44100)
    (define-stub! '%audio-iterate (lambda () *unspecified*))
    (define-stub! '%audio-state (lambda () 'unavailable))
    (define-stub! '%audio-finalize (lambda () (set! finalized #t)))
    (define-stub! '%audio-is-finalized? (lambda () finalized))
    (define-stub! '%audio-samples-written (lambda () 0))
    (define-stub! '%tone (lambda (channel time parameters) *unspecified*))
    (define-stub! '%simple-tone (lambda (channel time parameters) *unspecified*))
    (define-stub! '%noise (lambda (channel time parameters) *unspecified*))
    (define-stub! '%simple-noise (lambda (channel time parameters) *unspecified*))
    (define-stub! '%beep (lambda () *unspecified*))
    (define-stub! 'audio-update-time update-time)
    (define-stub! 'audio-time->index
      (lambda (time)
        (inexact->exact (truncate (* (- time (update-time)) 44100)))))))

(define (audio-iterate)
  "This must be called at regular intervals in the main
loop so that the audio is processed."
  (%audio-iterate))

(define (audio-state)
  "This returns a symbol that described the current state
of the pulseaudio interface.  One of 'unconnected, 'connecting,
'authorizing, 'setting-name, 'failed, 'terminated', or 'ready, or
'unavailable if the PulseAudio extension could not be loaded."
  (%audio-state))

(define (audio-finalize)
  "This will shut down the audio system gracefully."
  (%audio-finalize))

(define (audio-is-finalized?)
  "Returns #t if the audio system has been shut down with (audio-finalize)"
  (%audio-is-finalized?))

(define (audio-samples-written)
  "Returns a count of the number of samples written to the audio
system since it initialized."
  (%audio-samples-written))

(define (tone channel time parameters)
  "Then enqueues a tone to play on the given CHANNEL, starting at the given TIME,
as described by a list of PARAMETERS.  PARAMETERS is a list of 12 numeric values
which are
DURATION_ATTACK, DURATION_DECAY, DURATION_SUSTAIN, DURATION_RELEASE in seconds
FREQUENCY_INITIAL, FREQUENCY_ATTACK, FREQUENCY_SUSTAIN, FREQUENCY_RELEASE in Hz
AMPLITUDE_ATTACK, AMPLITUDE_SUSTAIN from 0.0 to 1.0
DUTY, which is ratio of up to down in the waveform from ~0.3 to ~0.7,
WAVEFORM 0=square 1=sine"
  (%tone channel time parameters))

(define (simple-tone channel time parameters)
  "Then enqueues a square wave tone play on the given CHANNEL, starting at the given TIME,
as described by a list of PARAMETERS.  PARAMETERS is a list of 5 numeric values
which are
DURATION_DECAY, DURATION_SUSTAIN in seconds
FREQUENCY in Hz
AMPLITUDE_ATTACK, AMPLITUDE_SUSTAIN from 0.0 to 1.0"
  (%simple-tone channel time parameters))

(define (noise channel time parameters)
  "Then enqueues a noise to play on the given CHANNEL, starting at the given TIME,
as described by a list of PARAMETERS.  PARAMETERS is a list of 12 numeric values
which are
DURATION_ATTACK, DURATION_DECAY, DURATION_SUSTAIN, DURATION_RELEASE in seconds
FREQUENCY_INITIAL, FREQUENCY_ATTACK, FREQUENCY_SUSTAIN, FREQUENCY_RELEASE in Hz
AMPLITUDE_ATTACK, AMPLITUDE_SUSTAIN from 0 to 1.0
DUTY, which is ratio of up to down in the waveform from ~0.3 to ~0.7,
WAVEFORM 0=square 1=sine"
  (%noise channel time parameters))

(define (simple-noise channel time parameters)
  "Then enqueues a square wave noise to play on the given CHANNEL, starting at the given TIME,
as described by a list of PARAMETERS.  PARAMETERS is a list of 5 numeric values
which are
DURATION_DECAY, DURATION_SUSTAIN in seconds
FREQUENCY in Hz
AMPLITUDE_ATTACK, AMPLITUDE_SUSTAIN from 0 to 1.0"
  (%simple-noise channel time parameters))

(define (Beep)
  "This enqueues a beep to play on channel zero as soon as possible."
  (%beep))


(define (pulseaudio-set-write-cb! func)
  "This registers a callback function to be called whenever Pulseaudio
is preparing to write new samples.  The callback function should take
two parameters: N and TIME-TO-LIVE.  N is the number of samples being
requested, and TIME-TO-LIVE is the number of microseconds until these
samples actually play."
  (set! %audio-write-cb func))

(define (audio-idle-action-activate TT event state)
  (when (idle-event? event)
        (audio-iterate)))

(define (pulseaudio-idle-handler)
  (action-new "audio-idle" #t '() audio-idle-action-activate #f))


