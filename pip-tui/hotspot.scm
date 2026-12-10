(define-module (pip-tui hotspot)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (pip-tui string-lib)
  #:use-module (pip-tui typecheck)
  #:export (
            hotspot?
            hotspot-new
            hotspot-get-start-y
            hotspot-get-start-x
            hotspot-get-end-y
            hotspot-get-end-x
            hotspots-from-string-list
            in-hotspot?
            ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; HOTSPOT

;; A hotspot is highlighted text in a text buffer.  If it occupies
;; more than one line, it wraps around in a text-like fashion.

(define-record-type <hotspot>
  (%hotspot-new start-y                  ; line #
               start-x                  ; cell #
               start-i                  ; codepoint #
               end-y
               end-x
               end-i
               text)
  hotspot?
  (start-y hotspot-get-start-y hotspot-set-start-y!)
  (start-x hotspot-get-start-x hotspot-set-start-x!)
  (start-i hotspot-get-start-i hotspot-set-start-i!)
  (end-y hotspot-get-end-y hotspot-set-end-y!)
  (end-x hotspot-get-end-x hotspot-set-end-x!)
  (end-i hotspot-get-end-i hotspot-set-end-i!)
  (text hotspot-get-text hotspot-set-text!))

(define (hotspot-new start-y start-x start-i end-y end-x end-i text)
  "Returns a hotspot from line START-Y, cell START-X and codepoint
START-I to line END-Y, cell END-X and codepoint END-I, of TEXT, a list
of strings.  The places are exact integers, 0 or more, and the end is
not before the start."
  (for-each (lambda (n)
              (check-type "hotspot-new" exact-non-negative-integer? n
                          "an exact integer, 0 or more"))
            (list start-y start-x start-i end-y end-x end-i))
  (check-range "hotspot-new" (lambda (y) (>= y start-y)) end-y
               "a line at or after the start")
  (when (= start-y end-y)
    (check-range "hotspot-new" (lambda (x) (>= x start-x)) end-x
                 "a cell at or after the start")
    (check-range "hotspot-new" (lambda (i) (>= i start-i)) end-i
                 "a codepoint at or after the start"))
  (check-type "hotspot-new" (lambda (t) (and (list? t) (every string? t))) text
              "a list of strings")
  (%hotspot-new start-y start-x start-i end-y end-x end-i text))

(define (in-hotspot? hotspot y x)
  "Checks to see if the position y,x is clickable location in a
hotspot."
  (check-type "in-hotspot?" hotspot? hotspot "a hotspot")
  (check-type "in-hotspot?" exact-integer? y "an exact integer")
  (check-type "in-hotspot?" exact-integer? x "an exact integer")
  (let ((start-x (hotspot-get-start-x hotspot))
        (start-y (hotspot-get-start-y hotspot))
        (end-x (hotspot-get-end-x hotspot))
        (end-y (hotspot-get-end-y hotspot)))
    (or (and (= y start-y)
             (= y end-y)
             (>= x start-x)
             (<= x end-x))
        (and (not (= start-y end-y))
             (>= y start-y)
             (<= y end-y)
             (or (and (= y start-y) (>= x start-x))
                 (and (= y end-y) (<= x end-x))
                 (and (not (= y start-y)) (not (= y end-y))))))))

(define (hotspot-new-from-brace-pairs str-list brace-pairs-list)
  "Given a list of strings and a 4-element list of the form START-LINE
START-INDEX END-LINE END-INDEX, this creates a new <hotspot>."
  (let ([y1 (first brace-pairs-list)]
        [i1 (second brace-pairs-list)]
        [y2 (third brace-pairs-list)]
        [i2 (fourth brace-pairs-list)])
    (let ([x1 (substring-width (list-ref str-list y1) 0 i1)]
          [x2 (substring-width (list-ref str-list y2) 0 (1+ i2))])
      (hotspot-new y1 x1 i1 y2 x2 i2
                   (append (substring-list str-list y1 i1 y2 i2))))))

(define (hotspots-from-string-list strlist)
  "Returns a list of hotspots found in a list of strings.  Hotspots
are denoted in strings as text enclosed in bracket pairs."
  (check-type "hotspots-from-string-list"
              (lambda (l) (and (list? l) (every string? l))) strlist
              "a list of strings")
  (map
   (lambda (brace-pairs-list)
     (hotspot-new-from-brace-pairs strlist brace-pairs-list))
   (string-list-find-brace-pairs strlist #\[ #\])))
