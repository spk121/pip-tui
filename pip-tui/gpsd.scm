;;; (pip-tui gpsd) -- ask gpsd where we are

;;; gpsd is the daemon that reads GPS receivers and serves their data
;;; as JSON over TCP, on port 2947 of localhost by default.  This module
;;; asks it, in plain Scheme, for the latest fix.
;;;
;;;   (gpsd-available?)  => "3.25", gpsd's version, or #f if no gpsd
;;;                         answered
;;;   (gpsd-fix)         => the latest report of time, position and
;;;                         velocity, or #f
;;;
;;; Each call opens a connection, asks, and closes it, so a program
;;; can call them whenever it likes, such as from an idle handler, and
;;; nothing is left open in between.  Both take keywords #:host,
;;; #:port and #:timeout, in seconds, which bounds the whole call.
;;;
;;; A fix is gpsd's TPV report as an association list, with gpsd's
;;; names as symbols.  It holds only what the receiver knows at the
;;; moment; the fields that matter most are
;;;
;;;   mode     0 unknown, 1 no fix, 2 two-dimensional, 3 with altitude
;;;   time     the time of the fix, as an ISO 8601 string in UTC
;;;   lat lon  latitude and longitude in degrees, north and east positive
;;;   altHAE   height above the ellipsoid, in meters
;;;   altMSL   height above mean sea level, in meters
;;;   speed    speed over the ground, in meters per second
;;;   track    course over the ground, in degrees from true north
;;;   climb    vertical speed, in meters per second
;;;   eph epv  estimated horizontal and vertical errors, in meters
;;;   device   the receiver that made it
;;;
;;; For example (assq-ref (gpsd-fix) 'lat).  See gpsd_json(5) for the
;;; rest.
;;;
;;; gpsd may not be reading the receiver until a client asks: then the
;;; first answer has no fix, and gpsd-fix asks again until the receiver
;;; reports one or the timeout runs out.  It returns #f if gpsd is not
;;; there or has no receiver, and the best report it got otherwise,
;;; even one with mode 1.  If gpsd has several receivers, it returns
;;; the report with the highest mode.

(define-module (pip-tui gpsd)
  #:use-module (ice-9 match)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (pip-tui typecheck)
  #:export (gpsd-available?
            gpsd-fix
            gpsd-default-host
            gpsd-default-port))

(define gpsd-default-host "localhost")
(define gpsd-default-port 2947)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; JSON

;; A small JSON reader: enough for gpsd, which sends one object per
;; line.  Objects become association lists with symbol keys, arrays
;; lists, true and false #t and #f, and null the symbol null.

(define (json-error msg port)
  (scm-error 'json-error "json-string->scm" msg '() #f))

(define (skip-space port)
  (let ((c (peek-char port)))
    (when (and (char? c) (memv c '(#\space #\tab #\newline #\return)))
      (read-char port)
      (skip-space port))))

(define (expect port str)
  (string-for-each
   (lambda (want)
     (unless (eqv? (read-char port) want)
       (json-error (string-append "expected " str) port)))
   str))

(define (read-hex4 port)
  (let* ((s (list->string (list (read-char port) (read-char port)
                                (read-char port) (read-char port))))
         (n (string->number s 16)))
    (or n (json-error "bad \\u escape" port))))

(define (read-json-string port)
  ;; The opening quote has been read.
  (let loop ((acc '()))
    (let ((c (read-char port)))
      (cond
       ((eof-object? c) (json-error "unterminated string" port))
       ((char=? c #\") (list->string (reverse acc)))
       ((char=? c #\\)
        (let ((e (read-char port)))
          (case e
            ((#\" #\\ #\/) (loop (cons e acc)))
            ((#\b) (loop (cons #\backspace acc)))
            ((#\f) (loop (cons #\page acc)))
            ((#\n) (loop (cons #\newline acc)))
            ((#\r) (loop (cons #\return acc)))
            ((#\t) (loop (cons #\tab acc)))
            ((#\u)
             (let ((n (read-hex4 port)))
               (if (and (<= #xD800 n #xDBFF) (eqv? (peek-char port) #\\))
                   ;; A surrogate pair.
                   (begin
                     (expect port "\\u")
                     (let ((lo (read-hex4 port)))
                       (loop (cons (integer->char
                                    (+ #x10000 (* (- n #xD800) #x400)
                                       (- lo #xDC00)))
                                   acc))))
                   (loop (cons (integer->char
                                (if (<= #xD800 n #xDFFF) #xFFFD n))
                               acc)))))
            (else (json-error "bad escape" port)))))
       (else (loop (cons c acc)))))))

(define (read-json-number port)
  (let loop ((acc '()))
    (let ((c (peek-char port)))
      (if (and (char? c) (or (char-numeric? c) (memv c '(#\- #\+ #\. #\e #\E))))
          (loop (cons (read-char port) acc))
          (or (string->number (list->string (reverse acc)))
              (json-error "bad number" port))))))

(define (read-json-sequence port close read-item)
  ;; The opening bracket has been read.
  (skip-space port)
  (if (eqv? (peek-char port) close)
      (begin (read-char port) '())
      (let loop ((acc (list (read-item))))
        (skip-space port)
        (let ((c (read-char port)))
          (cond
           ((eqv? c #\,) (loop (cons (read-item) acc)))
           ((eqv? c close) (reverse acc))
           (else (json-error "expected , or a closing bracket" port)))))))

(define (read-json port)
  (skip-space port)
  (let ((c (peek-char port)))
    (cond
     ((eof-object? c) (json-error "unexpected end" port))
     ((char=? c #\{)
      (read-char port)
      (read-json-sequence
       port #\}
       (lambda ()
         (skip-space port)
         (unless (eqv? (read-char port) #\")
           (json-error "expected a key" port))
         (let ((key (string->symbol (read-json-string port))))
           (skip-space port)
           (expect port ":")
           (cons key (read-json port))))))
     ((char=? c #\[)
      (read-char port)
      (read-json-sequence port #\] (lambda () (read-json port))))
     ((char=? c #\") (read-char port) (read-json-string port))
     ((char=? c #\t) (expect port "true") #t)
     ((char=? c #\f) (expect port "false") #f)
     ((char=? c #\n) (expect port "null") 'null)
     (else (read-json-number port)))))

(define (json-string->scm str)
  "Read the JSON value in STR."
  (call-with-input-string str
    (lambda (port)
      (let ((v (read-json port)))
        (skip-space port)
        (unless (eof-object? (peek-char port))
          (json-error "text after the value" port))
        v))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Talking to gpsd

;; Times are in internal time units, from get-internal-real-time.

(define (deadline-after seconds)
  (+ (get-internal-real-time)
     (inexact->exact (round (* seconds internal-time-units-per-second)))))

(define (seconds-left deadline)
  (max 0 (/ (- deadline (get-internal-real-time))
            internal-time-units-per-second 1.0)))

(define (select-timeout seconds)
  ;; select's timeout as seconds and microseconds.
  (let ((us (inexact->exact (round (* seconds 1000000)))))
    (values (quotient us 1000000) (remainder us 1000000))))

(define (wait-for-write sock deadline)
  (call-with-values (lambda () (select-timeout (seconds-left deadline)))
    (lambda (s us)
      (match (select '() (list sock) '() s us)
        ((_ (_ . _) _) #t)
        (_ #f)))))

(define (connect-to ai deadline)
  ;; A socket connected to the address in AI, or #f.
  (let ((sock (socket (addrinfo:fam ai) SOCK_STREAM 0)))
    (catch 'system-error
      (lambda ()
        (let ((flags (fcntl sock F_GETFL)))
          (fcntl sock F_SETFL (logior flags O_NONBLOCK))
          (catch 'system-error
            (lambda () (connect sock (addrinfo:addr ai)))
            (lambda args
              (unless (= (system-error-errno args) EINPROGRESS)
                (apply throw args))))
          (if (and (wait-for-write sock deadline)
                   (zero? (getsockopt sock SOL_SOCKET SO_ERROR)))
              (begin
                (fcntl sock F_SETFL flags)
                sock)
              (begin (close-port sock) #f))))
      (lambda args
        (close-port sock)
        #f))))

(define (lookup host port flags)
  (catch 'getaddrinfo-error
    (lambda ()
      (getaddrinfo host (number->string port) (logior AI_NUMERICSERV flags)
                   0 SOCK_STREAM))
    (lambda args '())))

(define (resolve host port deadline)
  ;; The addresses of HOST.  getaddrinfo cannot be interrupted, and a
  ;; name may take the resolver much longer than the deadline, so a
  ;; name is looked up in a thread that is left behind if it is late.
  (let ((numeric (lookup host port AI_NUMERICHOST)))
    (if (pair? numeric)
        numeric
        (let* ((thread (call-with-new-thread (lambda () (lookup host port 0))))
               (t (gettimeofday))
               (us (+ (cdr t) (inexact->exact
                               (round (* 1000000 (seconds-left deadline)))))))
          (join-thread thread
                       (cons (+ (car t) (quotient us 1000000))
                             (remainder us 1000000))
                       '())))))

(define (gpsd-connect host port deadline)
  (let ((addrs (resolve host port deadline)))
    (any (lambda (ai) (and (positive? (seconds-left deadline))
                           (connect-to ai deadline)))
         addrs)))

;; The longest line read.  gpsd's longest reports are a few kilobytes.
(define max-line-length 65536)

(define (read-line-before sock deadline)
  ;; The next line from SOCK, or #f if it does not come before the
  ;; deadline, is too long, or the connection closes.
  (let loop ((acc '()) (n 0))
    (cond
     ((or (> n max-line-length) (not (positive? (seconds-left deadline)))) #f)
     ((char-ready? sock)
      (let ((c (read-char sock)))
        (cond
         ((eof-object? c) #f)
         ((char=? c #\newline) (list->string (reverse acc)))
         (else (loop (cons c acc) (1+ n))))))
     (else
      (call-with-values
          (lambda () (select-timeout (min (seconds-left deadline) 0.05)))
        (lambda (s us)
          (select (list sock) '() '() s us)
          (loop acc n)))))))

(define (read-report sock deadline class)
  ;; The next report of class CLASS, a string, or #f.  Lines that are
  ;; not JSON objects are skipped.
  (let loop ()
    (let ((line (read-line-before sock deadline)))
      (and line
           (let ((obj (false-if-exception (json-string->scm line))))
             (if (and (pair? obj) (equal? (assq-ref obj 'class) class))
                 obj
                 (loop)))))))

(define (send sock str)
  (catch 'system-error
    (lambda () (display str sock) (force-output sock) #t)
    (lambda args #f)))

(define (check-gpsd-args who host port timeout)
  (check-type who string? host "a string")
  (check-type who exact-integer? port "an exact integer")
  (check-range who (lambda (p) (<= 1 p 65535)) port "a port from 1 to 65535")
  (check-type who real? timeout "a real number")
  (check-range who non-negative-real? timeout "0 or more"))

(define (call-with-gpsd host port timeout proc)
  ;; Call (PROC SOCK DEADLINE VERSION) on a connection to gpsd, where
  ;; VERSION is gpsd's greeting, and close it afterwards.  Return #f if
  ;; gpsd does not answer.
  (let* ((deadline (deadline-after timeout))
         (sock (gpsd-connect host port deadline)))
    (and sock
         (dynamic-wind
           (lambda () #t)
           (lambda ()
             (let ((version (read-report sock deadline "VERSION")))
               (and version (proc sock deadline version))))
           (lambda () (close-port sock))))))

(define* (gpsd-available? #:key
                          (host gpsd-default-host)
                          (port gpsd-default-port)
                          (timeout 1))
  "Return gpsd's version, as a string such as \"3.25\", if gpsd answers
at HOST and PORT within TIMEOUT seconds, or #f."
  (check-gpsd-args "gpsd-available?" host port timeout)
  (call-with-gpsd host port timeout
                  (lambda (sock deadline version)
                    (let ((release (assq-ref version 'release)))
                      (if (string? release) release "")))))

(define (tpv-mode tpv)
  (let ((m (and tpv (assq-ref tpv 'mode))))
    (if (number? m) m 0)))

(define (best-tpv poll)
  ;; The TPV report with the highest mode in a POLL, or #f.
  (let ((tpvs (filter pair? (or (assq-ref poll 'tpv) '()))))
    (and (pair? tpvs)
         (reduce (lambda (a b) (if (> (tpv-mode a) (tpv-mode b)) a b))
                 #f tpvs))))

(define (better a b)
  ;; The better of an earlier report A and a later one B: the one with
  ;; the higher mode, or the later if they are as good.
  (cond ((not a) b)
        ((not b) a)
        ((>= (tpv-mode b) (tpv-mode a)) b)
        (else a)))

(define* (gpsd-fix #:key
                   (host gpsd-default-host)
                   (port gpsd-default-port)
                   (timeout 2))
  "Return gpsd's latest TPV report, the time, position and velocity of
the last fix, as an association list such as ((mode . 3) (lat . 48.1)
...).  Return #f if no gpsd answers at HOST and PORT, or if it has no
receiver or no report within TIMEOUT seconds."
  (check-gpsd-args "gpsd-fix" host port timeout)
  (call-with-gpsd
   host port timeout
   (lambda (sock deadline version)
     ;; Without json, WATCH wakes the receivers but streams nothing,
     ;; so that each POLL is answered with the latest reports.
     (and (send sock "?WATCH={\"enable\":true};")
          (let ((devices (read-report sock deadline "DEVICES")))
            (and devices
                 (pair? (or (assq-ref devices 'devices) '()))
                 (let loop ((best #f))
                   (if (not (send sock "?POLL;"))
                       best
                       (let* ((poll (read-report sock deadline "POLL"))
                              (best (better best (and poll (best-tpv poll)))))
                         (cond
                          ((not poll) best)
                          ((>= (tpv-mode best) 2) best)
                          ((< (seconds-left deadline) 0.25) best)
                          (else
                           ;; Give the receiver time to report.
                           (usleep 250000)
                           (loop best))))))))))))
