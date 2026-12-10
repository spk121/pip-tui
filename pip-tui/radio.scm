;;; (pip-tui radio) -- radio stations on the audio engine's music

;;; A station is a list of songs, played in turn and round again: sound
;;; files, chiptune song files (see (pip-tui chiptune)), or tunes.
;;; The radio plays one station at a time as the music of
;;; (pip-tui audio):
;;;
;;;   (define jazz (make-station "Jazz" '("a.ogg" "b.flac" "c.wav")))
;;;   (define news (make-station "News" news-files #:mode 'live))
;;;   (radio-tune! jazz)
;;;   (radio-skip!)
;;;   (radio-tune! news)
;;;   (radio-off!)
;;;
;;; A station's place is a song and how far into it, which
;;; (station-place STATION) returns as (INDEX . SECONDS).  How a
;;; station keeps its place while the radio is tuned elsewhere is its
;;; mode:
;;;
;;; - resume, the default, picks up where the station was left.
;;;
;;; - live behaves as if the station had kept playing all along.  Its
;;;   place is the time since its epoch, by its clock, modulo the
;;;   length of the playlist, however many times round that is.  By
;;;   default the epoch is 0 and the clock is the time of day, so a
;;;   live station is at the same place in every program that has it,
;;;   and in every run.  Skipping a song moves the station's timeline
;;;   on, so that the next song starts now.
;;;
;;; A song may also be a URL, an online stream played through ffmpeg.
;;; A stream has no length, so only a resume station plays one, and it
;;; plays it from wherever the stream is when tuned, reconnecting.  If
;;; the stream ends or drops, the station goes on to its next song, which
;;; for a station of one stream reconnects to it.
;;;
;;; Other songs whose length cannot be known are left out: files that
;;; cannot be read, or whose header does not say, and tunes with no end.
;;;
;;; Static can play before a station, as when a real radio is tuned,
;;; both on changing station and on first turning the radio on:
;;;
;;;   (radio-set-static! #t)          ; the built-in static-tune
;;;   (radio-set-static! "hiss.wav")  ; or any song of known length
;;;   (radio-tune! jazz #:static #f)  ; or none, this once
;;;
;;; The static plays as the music, and the station's song is queued to
;;; follow it with no gap.  A live station is joined where it will be
;;; when the static ends.  Skipping a song plays no static.
;;;
;;; The radio queues each song as the one before starts, so that they
;;; play with no gap, and it learns that one has started from the
;;; engine's events.  So it needs the events taken: the action from
;;; audio-idle-handler does that, or a call to audio-take-events.  If
;;; they are not taken for longer than a song, the music stops at its
;;; end, and when they are, the radio starts again: a resume station at
;;; the next song, a live station where its clock says.

(define-module (pip-tui radio)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (pip-tui audio)
  #:use-module (pip-tui chiptune)
  #:use-module (pip-tui typecheck)
  #:export (make-station
            station?
            station-name
            station-mode
            station-songs
            station-place
            station-length
            radio-tune!
            radio-skip!
            radio-off!
            radio-station
            radio-static
            radio-set-static!
            static-tune))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Stations

(define-record-type <station>
  (%make-station name mode songs sources durations starts length epoch clock shift place)
  station?
  (name station-name)
  (mode station-mode)
  (songs songs-vector)                  ; the songs given that can be played
  (sources sources)                     ; and what plays them
  (durations durations)                 ; seconds, exact
  (starts starts)                       ; where each starts in the playlist
  (length station-length)               ; seconds, exact
  (epoch station-epoch)
  (clock station-clock)
  (shift station-shift set-station-shift!) ; live: seconds skipped
  (place saved-place set-saved-place!))    ; resume: (INDEX . SECONDS)

(define (time-of-day)
  (let ((t (gettimeofday)))
    (+ (car t) (/ (cdr t) 1000000))))

(define (url? s)
  (let ((colon (string-contains s "://")))
    (and colon (> colon 0)
         (string-every (lambda (c) (or (char-alphabetic? c) (char-numeric? c)
                                       (memv c '(#\+ #\- #\.))))
                       (substring s 0 colon)))))

(define (song->source song)
  "What plays SONG: a URL, a file name of a sound file or a chiptune song
file, a tune, or a source.  Or #f, if it cannot be read."
  (cond
   ((or (file-source? song) (chiptune-source? song) (command-source? song)) song)
   ((tune? song) (chiptune-source song))
   ((not (string? song)) #f)
   ((url? song) (stream-source song))
   ((chiptune-song-file? song)
    (false-if-exception (chiptune-source (load-chiptune-song song))))
   (else (file-source song))))

(define* (make-station name songs #:key (mode 'resume) (epoch 0)
                       (clock time-of-day))
  "Make a station called NAME, which plays SONGS in turn.  Each song is
a URL, played through ffmpeg; the name of a sound file or a chiptune
song file; a tune; or a source.  MODE is resume or live.  A live
station's place is the time in seconds since EPOCH, as (CLOCK) gives it,
modulo the playlist's length."
  (check-type "make-station" string? name "a string")
  (check-type "make-station" list? songs "a list")
  (unless (memq mode '(resume live))
    (error "make-station: the mode is neither resume nor live:" mode))
  (check-type "make-station" real? epoch "a real number")
  (check-type "make-station" procedure? clock "a procedure")
  (let* ((known (filter-map
                 (lambda (song)
                   (let* ((src (song->source song))
                          (d (and src (source-duration src))))
                     (cond
                      ((and d (positive? d)) (list song src d))
                      ;; A stream has no length.  A resume station plays
                      ;; it from wherever it is now, each time.
                      ((and (command-source? src) (eq? mode 'resume))
                       (list song src #f))
                      (else #f))))
                 songs))
         (durs (map caddr known))
         (starts (let loop ((ds durs) (at 0) (acc '()))
                   (if (null? ds)
                       (reverse acc)
                       (loop (cdr ds) (+ at (or (car ds) 0)) (cons at acc))))))
    (%make-station name mode
                   (list->vector (map car known))
                   (list->vector (map cadr known))
                   (list->vector durs)
                   (list->vector starts)
                   (and (every identity durs) (apply + durs))
                   epoch clock 0 (cons 0 0))))

(define (station-songs station)
  "Return the songs the station plays, leaving out those it cannot: files
that cannot be read, and songs of unknown length on a live station."
  (vector->list (songs-vector station)))

(define (song-count station)
  (vector-length (songs-vector station)))

(define (song-at station i offset)
  "What plays song I of STATION from OFFSET seconds into it."
  (let ((src (vector-ref (sources station) i)))
    (if (command-source? src)
        src                             ; a stream starts afresh
        (source-from src (+ (source-start src) offset)))))
(define (duration station i) (vector-ref (durations station) i))

(define (next-index station i)
  (modulo (1+ i) (song-count station)))

(define* (live-offset station #:optional (ahead 0))
  "Where the live STATION is in its playlist now, or AHEAD seconds from
now, from 0 up to its length."
  (let ((len (station-length station))
        (t (+ (- ((station-clock station)) (station-epoch station))
              (station-shift station) ahead)))
    ;; Exact, and right however many times round the playlist T is.
    (- t (* len (floor (/ t len))))))

(define (offset->place station offset)
  (let loop ((i (1- (song-count station))))
    (if (<= (vector-ref (starts station) i) offset)
        (cons i (- offset (vector-ref (starts station) i)))
        (loop (1- i)))))

(define* (live-place station #:optional (ahead 0))
  (let ((place (offset->place station (live-offset station ahead))))
    ;; With an inexact clock, the offset can round to the very end.
    (if (>= (cdr place) (duration station (car place)))
        (cons (next-index station (car place)) 0)
        place)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The radio

(define current #f)                     ; the station tuned, or #f
(define ids '())                        ; engine ids of its songs: (ID . INDEX)
(define playing #f)                     ; the id of the song heard, or #f
(define queued #f)                      ; the id of the song queued, or #f
(define failures 0)                     ; songs in a row that failed

(define (radio-station)
  "Return the station the radio is tuned to, or #f."
  current)

(define (heard-place)
  "The place of the current station's song that is heard, or #f."
  (let ((pos (music-position)))
    (and pos
         (let ((i (assv-ref ids (car pos))))
           (and i (cons i (cdr pos)))))))

(define* (station-place station #:optional (ahead 0))
  "Return STATION's place as (INDEX . SECONDS), where INDEX counts the
songs of (station-songs STATION) from 0, or #f if it has none.  For a
live station, this is where it will be AHEAD seconds from now."
  (check-type "station-place" station? station "a station")
  (check-type "station-place" real? ahead "a real number")
  (cond
   ((zero? (song-count station)) #f)
   ((eq? (station-mode station) 'live) (live-place station ahead))
   ((and (eq? station current) (heard-place)))
   (else (saved-place station))))

(define (save-place!)
  (when (and current (eq? (station-mode current) 'resume))
    (let ((place (heard-place)))
      (when place
        (set-saved-place! current place)))))

(define (remember! id i)
  (when id
    (set! ids (cons (cons id i) ids)))
  id)

(define* (play-place! place #:key (fade 0.01))
  "Play the current station from PLACE."
  (set! ids '())
  (set! queued #f)
  (set! playing
        (remember! (music-play! (song-at current (car place) (cdr place))
                                #:fade fade)
                   (car place))))

(define (play-after-static! static place fade)
  "Play STATIC, a source, then the current station from PLACE."
  (set! ids '())
  (set! playing #f)
  (music-play! static #:fade fade)
  (set! queued (remember! (music-queue! (song-at current (car place) (cdr place)))
                          (car place))))

(define* (start-station! fade #:optional static)
  (let* ((ahead (if static (source-duration static) 0))
         (place (station-place current ahead)))
    (cond
     ((and place static) (play-after-static! static place fade))
     (place (play-place! place #:fade fade))
     (else
      (music-stop! #:fade fade)
      (set! ids '())
      (set! playing #f)
      (set! queued #f)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Static

(define (static-tune)
  "Return a tune of about 0.6 seconds of radio static: hiss in two
bands, with crackles, that swells and fades away."
  (let ((t (make-tune)))
    (tune-note! t 0 0 #:freq 9000 #:noise #t #:attack 0.05 #:decay 0.1
                #:sustain 0.3 #:release 0.15 #:level 0.7 #:sustain-level 0.5)
    (tune-note! t 1 0 #:freqs '(1800 2600 1400 900) #:noise #t #:attack 0.08
                #:decay 0.15 #:sustain 0.2 #:release 0.17 #:level 0.5
                #:sustain-level 0.35)
    ;; Crackles: short loud pops at uneven times.
    (for-each (lambda (at f)
                (tune-note! t 2 at #:freq f #:noise #t #:attack 0.001
                            #:decay 0.012 #:sustain 0 #:release 0.008
                            #:level 0.8 #:sustain-level 0.3))
              '(0.04 0.11 0.19 0.23 0.34 0.41 0.47)
              '(4000 6500 3000 7500 5000 3500 6000))
    ;; A faint whistle, as of a carrier between stations.
    (tune-note! t 3 0.1 #:freqs '(2400 1900 2100 1700) #:wave 'sine
                #:attack 0.1 #:decay 0.15 #:sustain 0.1 #:release 0.15
                #:level 0.15 #:sustain-level 0.1)
    (tune-end! t)
    t))

(define static-src #f)                  ; the source of the static, or #f
(define static-song #f)                 ; and what it was made from

(define (static->source song who)
  (let* ((src (song->source (if (eq? song #t) (static-tune) song)))
         (d (and src (source-duration src))))
    (unless (and d (positive? d))
      (scm-error 'misc-error who
                 "static must be a song of known length: ~S" (list song) #f))
    src))

(define (radio-static)
  "Return what plays as static before a station: what was given to
radio-set-static!, or #f for none."
  static-song)

(define (radio-set-static! song)
  "Play SONG as static before each station the radio is tuned to, and
before the first when the radio is turned on: #t for (static-tune), a
song as a station takes, whose length is known, or #f for none."
  (set! static-src (and song (static->source song "radio-set-static!")))
  (set! static-song song))

(define* (radio-tune! station #:key (fade 0.01) (static 'default))
  "Tune the radio to STATION, fading out what played over FADE seconds,
and play the station from its place.  STATIC, as radio-set-static!
takes it, plays first; by default, what was set with radio-set-static!."
  (check-type "radio-tune!" station? station "a station")
  (unless (eq? station current)
    (save-place!)
    ;; What plays is no longer the station's.
    (set! ids '())
    (set! current station)
    (set! failures 0)
    (start-station! fade
                    (cond
                     ((eq? static 'default) static-src)
                     (static (static->source static "radio-tune!"))
                     (else #f)))))

(define* (radio-skip! #:key (fade 0.01))
  "Start the station's next song now."
  (when (and current (positive? (song-count current)))
    (let* ((place (station-place current))
           (next (next-index current (car place))))
      (when (eq? (station-mode current) 'live)
        ;; Move the timeline on so that the next song starts now.
        (set-station-shift! current
                            (+ (station-shift current)
                               (- (duration current (car place)) (cdr place)))))
      (play-place! (cons next 0) #:fade fade))))

(define* (radio-off! #:key (fade 0.01))
  "Stop the radio, keeping the place of the station that played."
  (when current
    (save-place!)
    (set! current #f)
    (set! ids '())
    (set! playing #f)
    (set! queued #f)
    (music-stop! #:fade fade)))

(define (queue-after! i)
  (let ((next (next-index current i)))
    (set! queued (remember! (music-queue! (song-at current next 0))
                            next))))

(define (radio-event event)
  (when current
    (let ((i (and (pair? (cdr event)) (assv-ref ids (cadr event)))))
      (when i
        (let ((id (cadr event)))
          (case (car event)
            ((audio-music-started)
             (set! playing id)
             (set! failures 0)
             (when (eqv? id queued)
               (set! queued #f))
             (when (eq? (station-mode current) 'resume)
               (set-saved-place! current (cons i 0)))
             ;; If the song has already ended, the events were taken
             ;; late, and its end starts the station again instead.
             (let ((pos (music-position)))
               (when (and pos (eqv? (car pos) id))
                 (queue-after! i))))
            ((audio-music-ended)
             (let ((reason (caddr event)))
               (set! ids (alist-delete id ids eqv?))
               (when (eq? reason 'failed)
                 (set! failures (1+ failures)))
               (cond
                ((memq reason '(stopped skipped)) #f)
                ((> failures (song-count current))
                 ;; Every song fails: stop trying.
                 (set! playing #f)
                 (set! queued #f))
                ((eqv? id queued)
                 ;; The song queued could not be played: queue the
                 ;; next, which plays at once if nothing does.
                 (queue-after! i))
                ((and (eqv? id playing) (not queued))
                 ;; The song ended before the next was queued, because
                 ;; the events were not taken in time.
                 ;; Or it could not be played, and the next song is
                 ;; played instead.
                 (set! playing #f)
                 (if (and (eq? (station-mode current) 'live)
                          (eq? reason 'finished))
                     (start-station! 0.01)
                     (play-place! (cons (next-index current i) 0))))
                ((eqv? id playing)
                 (set! playing #f)))))))))))

(add-hook! audio-event-hook radio-event)
