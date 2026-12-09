;; Ask gpsd for a fix and print it.  Give a host, and optionally a
;; port, to ask a gpsd elsewhere:
;;
;;   ./uninstalled-env guile examples/gpsd-demo.scm [HOST [PORT]]
;;
;; Needs no guile-ncurses.  Without a GPS receiver, gpsfake from the
;; gpsd clients can play back a log of NMEA sentences instead.

(use-modules (ice-9 format)
             (pip-tui gpsd))

(setlocale LC_ALL "")

(define args (cdr (command-line)))
(define host (if (pair? args) (car args) gpsd-default-host))
(define port (if (> (length args) 1)
                 (string->number (cadr args))
                 gpsd-default-port))

(define (show fix key label units)
  (let ((v (assq-ref fix key)))
    (when v
      (format #t "~12a ~a~a~%" label v units))))

(let ((version (gpsd-available? #:host host #:port port)))
  (if (not version)
      (format #t "No gpsd answered at ~a port ~a.~%" host port)
      (let ((fix (gpsd-fix #:host host #:port port)))
        (format #t "gpsd ~a at ~a port ~a~%" version host port)
        (if (not fix)
            (format #t "It has no GPS receiver, or no report from one.~%")
            (begin
              (format #t "~12a ~a~%" "Fix"
                      (case (assq-ref fix 'mode)
                        ((3) "3D") ((2) "2D") ((1) "none") (else "unknown")))
              (show fix 'time "Time" "")
              (show fix 'lat "Latitude" "°")
              (show fix 'lon "Longitude" "°")
              (show fix 'altMSL "Altitude" " m above sea level")
              (show fix 'speed "Speed" " m/s")
              (show fix 'track "Course" "° from true north")
              (show fix 'climb "Climb" " m/s")
              (show fix 'eph "Error" " m horizontally")
              (show fix 'device "Receiver" ""))))))
