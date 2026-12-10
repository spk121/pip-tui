;;; (pip-tui chiptune) -- chiptune songs in files

;;; A chiptune song file is a list of actions for the chiptune
;;; generator.  It is read as data, never run:
;;;
;;;   ;; Shelter march, for pip-tui
;;;   (chiptune-song
;;;     (title "Shelter march")
;;;     (length 2)
;;;     (note 0 0 #:pitch c4 #:sustain 0.3)
;;;     (note 1 0.5 #:pitch e4 #:wave sine)
;;;     (repeat 4 0.5
;;;       (note 7 0 #:freq 800 #:noise #t #:attack 0 #:decay 0.05
;;;             #:sustain 0 #:release 0)))
;;;
;;; The actions are:
;;;
;;;   (note VOICE TIME KEYWORD VALUE ...)
;;;       a note on VOICE, from 0 to 7, TIME seconds into the song, with
;;;       the keywords of tune-note! in (pip-tui audio)
;;;   (repeat COUNT EVERY ACTION ...)
;;;       the ACTIONs COUNT times, each time EVERY seconds later
;;;   (title STRING)
;;;       the song's title
;;;   (length SECONDS)
;;;       where the song ends; by default, where its last note ends.  A
;;;       song can end with a rest.
;;;
;;; A song's notes are all known when it is loaded, so it has a length,
;;; and can start at any time into it: a radio station can resume one,
;;; or play it live, as it does a sound file.

(define-module (pip-tui chiptune)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:use-module (pip-tui audio)
  #:use-module (pip-tui typecheck)
  #:export (load-chiptune-song
            read-chiptune-song
            chiptune-song-file?
            chiptune-song-title))

(define titles (make-weak-key-hash-table))

(define (chiptune-song-title tune)
  "Return the title of TUNE, loaded from a song file, or #f."
  (hashq-ref titles tune))

(define (song-error fmt . args)
  (scm-error 'misc-error "read-chiptune-song" fmt args #f))

(define (error-message key args)
  ;; The message of an error thrown with KEY and ARGS, as by scm-error.
  (match args
    ((subr (? string? fmt) (? list? fmt-args) . rest)
     (apply format #f fmt fmt-args))
    (_ (format #f "~A" key))))

(define (read-chiptune-song port)
  "Read a chiptune song from PORT, and return it as a tune that has an
end."
  (check-type "read-chiptune-song" input-port? port "an input port")
  (let ((song (read port))
        (tune (make-tune)))
    (match song
      (('chiptune-song . actions)
       (let ((length #f))
         (define (do-action action offset)
           (match action
             (('note voice (? real? time) . keys)
              (catch #t
                (lambda ()
                  (apply tune-note! tune voice (+ offset time) keys))
                (lambda (key . args)
                  (song-error "~S: ~A" action (error-message key args)))))
             (('repeat (? exact-integer? count) (? real? every) . body)
              (do ((i 0 (1+ i))) ((>= i count))
                (for-each (lambda (a) (do-action a (+ offset (* i every)))) body)))
             (('title (? string? title))
              (hashq-set! titles tune title))
             (('length (? non-negative-real? seconds))
              (set! length seconds))
             (_ (song-error "not an action: ~S" action))))
         (for-each (lambda (a) (do-action a 0)) actions)
         (if length
             (tune-end! tune length)
             (tune-end! tune))
         tune))
      (_ (song-error "not a chiptune song: it does not start with (chiptune-song")))))

(define (load-chiptune-song path)
  "Load the chiptune song file PATH, and return it as a tune that has an
end."
  (check-type "load-chiptune-song" string? path "a string")
  (catch 'misc-error
    (lambda ()
      (call-with-input-file path read-chiptune-song))
    (lambda (key subr fmt args . rest)
      (scm-error 'misc-error "load-chiptune-song" "~A: ~A"
                 (list path (apply format #f fmt args)) #f))))

(define (chiptune-song-file? path)
  "Return #t if PATH is a chiptune song file: one whose first datum
starts with chiptune-song."
  (false-if-exception
   (call-with-input-file path
     (lambda (port)
       ;; Only text that starts with a list, after any comments.
       (let skip ()
         (let ((c (peek-char port)))
           (cond
            ((eof-object? c) #f)
            ((char-whitespace? c) (read-char port) (skip))
            ((char=? c #\;) (read-line port) (skip))
            ((char=? c #\()
             (match (read port)
               (('chiptune-song . _) #t)
               (_ #f)))
            (else #f))))))))
