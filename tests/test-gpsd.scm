;;; Tests of (pip-tui gpsd), against a fake gpsd in a thread.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ice-9 threads)
             (pip-tui gpsd))

(define json-string->scm (@@ (pip-tui gpsd) json-string->scm))

(test-begin "gpsd")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; JSON

(test-equal "an object" '((class . "TPV") (mode . 3))
  (json-string->scm "{\"class\":\"TPV\", \"mode\": 3}"))
(test-equal "an empty object and array" '(() ())
  (json-string->scm "[{}, [ ]]"))
(test-equal "numbers" '(0 -3 0.5 -1.25 1500.0 0.002)
  (json-string->scm "[0,-3,0.5,-1.25,1.5e3,2E-3]"))
(test-equal "true, false and null" '(#t #f null)
  (json-string->scm "[true, false, null]"))
(test-equal "escapes" "a\"b\\c/d\ne\tf"
  (json-string->scm "\"a\\\"b\\\\c\\/d\\ne\\tf\""))
(test-equal "\\u escapes, with a surrogate pair" "°😀"
  (json-string->scm "\"\\u00b0\\ud83d\\ude00\""))
(test-equal "nesting" '((tpv ((lat . 1) (lon . 2))))
  (json-string->scm "{\"tpv\":[{\"lat\":1,\"lon\":2}]}"))
(test-error "text after the value" #t (json-string->scm "{} x"))
(test-error "an unterminated string" #t (json-string->scm "\"abc"))
(test-error "a missing comma" #t (json-string->scm "[1 2]"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; A fake gpsd

;; It listens on a free port of 127.0.0.1 and serves one connection:
;; it sends GREETING, if any, or calls it with the connection if it is
;; a procedure, then reads commands, which end with a
;; semicolon, and answers each with the lines (ANSWER COMMAND), until
;; the client hangs up.  It returns the port.

;; The fake gpsd may write after the client has hung up.
(sigaction SIGPIPE SIG_IGN)

(define version-line
  "{\"class\":\"VERSION\",\"release\":\"3.25\",\"rev\":\"3.25\",\"proto_major\":3,\"proto_minor\":15}")

(define* (fake-gpsd answer #:key (greeting version-line))
  (let ((listener (socket AF_INET SOCK_STREAM 0)))
    (setsockopt listener SOL_SOCKET SO_REUSEADDR 1)
    (bind listener AF_INET INADDR_LOOPBACK 0)
    (listen listener 1)
    (let ((port (sockaddr:port (getsockname listener))))
      (call-with-new-thread
       (lambda ()
         (let ((conn (car (accept listener))))
           (close-port listener)
           (catch #t
             (lambda ()
               (cond
                ((procedure? greeting) (greeting conn))
                (greeting
                 (display greeting conn) (newline conn) (force-output conn)))
               (let loop ((acc '()))
                 (let ((c (read-char conn)))
                   (cond
                    ((eof-object? c) #t)
                    ((char=? c #\;)
                     (for-each (lambda (line)
                                 (display line conn) (newline conn))
                               (answer (list->string (reverse acc))))
                     (force-output conn)
                     (loop '()))
                    (else (loop (cons c acc)))))))
             (lambda args #f))
           (close-port conn))))
      port)))

(define (free-port)
  ;; A port that nothing listens on.
  (let ((s (socket AF_INET SOCK_STREAM 0)))
    (bind s AF_INET INADDR_LOOPBACK 0)
    (let ((p (sockaddr:port (getsockname s))))
      (close-port s)
      p)))

(define devices-line
  "{\"class\":\"DEVICES\",\"devices\":[{\"class\":\"DEVICE\",\"path\":\"/dev/ttyUSB0\",\"driver\":\"NMEA0183\"}]}")
(define watch-line
  "{\"class\":\"WATCH\",\"enable\":true,\"json\":false}")

(define (poll-line . tpvs)
  (string-append
   "{\"class\":\"POLL\",\"time\":\"2026-12-09T17:00:00.000Z\",\"active\":"
   (number->string (length tpvs))
   ",\"tpv\":[" (string-join tpvs ",") "],\"sky\":[]}"))

(define tpv-3d
  "{\"class\":\"TPV\",\"device\":\"/dev/ttyUSB0\",\"mode\":3,\"time\":\"2026-12-09T17:00:00.000Z\",\"lat\":48.1173,\"lon\":11.516666667,\"altHAE\":592.3,\"speed\":11.524,\"track\":84.4,\"climb\":0.0}")
(define tpv-no-fix
  "{\"class\":\"TPV\",\"device\":\"/dev/ttyUSB0\",\"mode\":1}")
(define tpv-woken
  "{\"class\":\"TPV\",\"device\":\"/dev/ttyUSB0\",\"mode\":0}")

;; A gpsd with one receiver, whose POLLs are answered in turn with the
;; TPV lists in POLLS, the last one over and over.
(define (gpsd-with-receiver . polls)
  (fake-gpsd
   (lambda (command)
     (cond
      ((string-prefix? "?WATCH=" command) (list devices-line watch-line))
      ((string=? "?POLL" command)
       (let ((tpvs (car polls)))
         (when (pair? (cdr polls)) (set! polls (cdr polls)))
         (list (apply poll-line tpvs))))
      (else '())))))

(define (elapsed thunk)
  ;; THUNK's value and the seconds it took.
  (let* ((t0 (get-internal-real-time))
         (v (thunk)))
    (values v (/ (- (get-internal-real-time) t0)
                 internal-time-units-per-second 1.0))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; gpsd-available?

(test-equal "gpsd-available? gives gpsd's version" "3.25"
  (gpsd-available? #:host "127.0.0.1" #:port (fake-gpsd (lambda (c) '()))))

(test-equal "gpsd-available? is #f with nothing listening" #f
  (gpsd-available? #:host "127.0.0.1" #:port (free-port)))

(test-equal "a host can be given by name" "3.25"
  (gpsd-available? #:host "localhost" #:port (fake-gpsd (lambda (c) '()))))

(test-equal "or for a host that does not exist" #f
  (gpsd-available? #:host "no-such-host.invalid"))

(call-with-values
    (lambda ()
      (elapsed (lambda ()
                 (gpsd-available? #:host "127.0.0.1" #:timeout 0.3
                                  #:port (fake-gpsd (lambda (c) '())
                                                    #:greeting #f)))))
  (lambda (v t)
    (test-equal "or for a server that does not answer" #f v)
    (test-assert "within the timeout" (< t 1))))

(define (flood text)
  ;; A greeting that sends TEXT over and over until the client hangs up.
  (lambda (conn)
    (let loop ()
      (display text conn)
      (force-output conn)
      (loop))))

(call-with-values
    (lambda ()
      (elapsed (lambda ()
                 (gpsd-available? #:host "127.0.0.1" #:timeout 0.3
                                  #:port (fake-gpsd (lambda (c) '())
                                                    #:greeting (flood "{\"class\":\"SKY\"}\n"))))))
  (lambda (v t)
    (test-equal "or for a server that sends other reports without end" #f v)
    (test-assert "still within the timeout" (< t 1))))

(call-with-values
    (lambda ()
      (elapsed (lambda ()
                 (gpsd-available? #:host "127.0.0.1" #:timeout 5
                                  #:port (fake-gpsd (lambda (c) '())
                                                    #:greeting (flood (make-string 1000 #\x)))))))
  (lambda (v t)
    (test-equal "or for a line without end" #f v)
    (test-assert "which is given up before the timeout" (< t 4))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; gpsd-fix

(let ((fix (gpsd-fix #:host "127.0.0.1"
                     #:port (gpsd-with-receiver (list tpv-3d)))))
  (test-equal "gpsd-fix gives the TPV report" 3 (assq-ref fix 'mode))
  (test-equal "with its position" '(48.1173 11.516666667 592.3)
    (map (lambda (k) (assq-ref fix k)) '(lat lon altHAE)))
  (test-equal "velocity" '(11.524 84.4 0.0)
    (map (lambda (k) (assq-ref fix k)) '(speed track climb)))
  (test-equal "and time" "2026-12-09T17:00:00.000Z" (assq-ref fix 'time)))

(test-equal "gpsd-fix is #f with nothing listening" #f
  (gpsd-fix #:host "127.0.0.1" #:port (free-port)))

(call-with-values
    (lambda ()
      (elapsed
       (lambda ()
         (gpsd-fix #:host "127.0.0.1"
                   #:port (fake-gpsd
                           (lambda (command)
                             (if (string-prefix? "?WATCH=" command)
                                 (list "{\"class\":\"DEVICES\",\"devices\":[]}"
                                       watch-line)
                                 (list (poll-line)))))))))
  (lambda (v t)
    (test-equal "or with no receiver" #f v)
    (test-assert "without waiting" (< t 0.5))))

(test-equal "a receiver just woken is asked again until it has a fix" 3
  (assq-ref (gpsd-fix #:host "127.0.0.1"
                      #:port (gpsd-with-receiver '() (list tpv-woken)
                                                 (list tpv-3d)))
            'mode))

(call-with-values
    (lambda ()
      (elapsed
       (lambda ()
         (gpsd-fix #:host "127.0.0.1" #:timeout 0.8
                   #:port (gpsd-with-receiver (list tpv-woken)
                                              (list tpv-no-fix))))))
  (lambda (v t)
    (test-equal "with no fix by the timeout, gives the best report" 1
      (assq-ref v 'mode))
    (test-assert "at the timeout" (< 0.5 t 1.5))))

(test-equal "of reports as good, gives the latest"
  "2026-12-09T17:00:01.000Z"
  (assq-ref (gpsd-fix #:host "127.0.0.1" #:timeout 0.8
                      #:port (gpsd-with-receiver
                              (list tpv-no-fix)
                              (list "{\"class\":\"TPV\",\"device\":\"/dev/ttyUSB0\",\"mode\":1,\"time\":\"2026-12-09T17:00:01.000Z\"}")))
            'time))

(test-equal "with several receivers, gives the best fix"
  "/dev/ttyUSB0"
  (assq-ref (gpsd-fix #:host "127.0.0.1"
                      #:port (gpsd-with-receiver
                              (list "{\"class\":\"TPV\",\"device\":\"/dev/ttyACM0\",\"mode\":1}"
                                    tpv-3d)))
            'device))

(test-equal "lines that are not JSON are skipped" 3
  (assq-ref (gpsd-fix #:host "127.0.0.1"
                      #:port (fake-gpsd
                              (lambda (command)
                                (if (string-prefix? "?WATCH=" command)
                                    (list "not json" devices-line watch-line)
                                    (list "{\"class\":\"ERROR\"}"
                                          (poll-line tpv-3d))))))
            'mode))

(define (gpsd-error-key thunk)
  (catch #t (lambda () (thunk) 'no-error) (lambda (key . args) key)))

(test-equal "the port is a number" 'wrong-type-arg
  (gpsd-error-key (lambda () (gpsd-available? #:port "2947"))))
(test-equal "from 1 to 65535" 'out-of-range
  (gpsd-error-key (lambda () (gpsd-fix #:port 70000))))
(test-equal "the timeout is not negative" 'out-of-range
  (gpsd-error-key (lambda () (gpsd-fix #:timeout -1))))

(test-end "gpsd")
