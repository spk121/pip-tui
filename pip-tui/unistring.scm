(define-module (pip-tui unistring)
  #:use-module (system foreign)
  #:use-module (rnrs bytevectors)
  #:use-module (pip-tui typecheck)
  #:export (string-width
	    string-split-at-line-breaks)
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define %unistring-library #f)
(define %u32-strwidth-c-function #f)
(define %u32-possible-linebreaks #f)

(define UC_BREAK_UNDEFINED 0)
(define UC_BREAK_PROHIBITED 1)
(define UC_BREAK_POSSIBLE 2)
(define UC_BREAK_MANDATORY 3)
(define UC_BREAK_HYPHENATION 4)

;; int u32_strwidth (const uint32_t *s, const char *encoding)
(define (u32-strwidth utf32-bytevector encoding)
  "Given a bytevector that contains a NULL-terminated UTF-32 string
and a string that is a locale encoding, this returns the number of
columns that the bytevector's UTF-32 string would occupy."
  (assert-bytevector utf32-bytevector)
  (assert-string encoding)
  (let* ((p-utf32-bytevector (bytevector->pointer utf32-bytevector))
	 (p-encoding (string->pointer encoding "ASCII")))
    (%u32-strwidth-c-function p-utf32-bytevector p-encoding)))

(define (string->null-terminated-utf32-bytevector str)
  (let* ((len (string-length str))
	 (bv (make-bytevector (* 4 (1+ len)) 0)))
    (do ((i 0 (1+ i)))
	((>= i len))
      (bytevector-u32-native-set! bv (* 4 i) (char->integer (string-ref str i))))
    (bytevector-u32-native-set! bv (* 4 len) 0)
    ;; (format #t "string ~s~%" str)
    ;;  (format #t "    bv ~s~%" bv)
    bv))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (string-width str)
  "Return the number of screen columns this string would occupy
on a character cell terminal."
  (assert-string str)
  ;; Create a null-terminated bytevector containing STR.  A NUL in STR,
  ;; a control character of no width, would end it early, so it is
  ;; left out.
  (u32-strwidth (string->null-terminated-utf32-bytevector
                 (string-delete #\nul str))
                "UTF-32"))

(define (string-possible-linebreaks str)
  "Return a list with an element for each character of STR: whether a
line may or must break before it, as a UC_BREAK constant."
  (let* ((n (string-length str))
         (output-bv (make-bytevector (max 1 n) UC_BREAK_UNDEFINED)))
    (unless (zero? n)
      (%u32-possible-linebreaks (bytevector->pointer
                                 (string->utf32 str (native-endianness)))
                                n
                                (string->pointer "UTF-8" "ASCII")
                                (bytevector->pointer output-bv)))
    (list-head (bytevector->u8-list output-bv) n)))

(define (string-split-at-line-breaks str width)
  "Split STR into lines no wider than WIDTH cells, breaking at newlines
and where the Unicode line-breaking rules allow.  Each line keeps the
spaces it ends with, which do not count towards its width.  A line
with nowhere to break may be wider than WIDTH."
  (assert-string str)
  (check-type "string-split-at-line-breaks" exact-non-negative-integer? width
              "a width, an exact integer 0 or more")
  (let ((breaks (list->vector (string-possible-linebreaks str)))
        (n (string-length str)))
    (define (fits? start end)
      (<= (string-width (string-trim-right (substring str start end) #\space))
          width))
    ;; Split the paragraph from START to END, which has no mandatory
    ;; breaks, at the last break that fits, again and again.
    (define (split-paragraph start end)
      (let loop ((start start) (lines '()))
        (if (>= start end)
            (reverse lines)
            ;; Try the breaks after START in order, until one does not
            ;; fit; the end of the paragraph is a break too.
            (let try ((i (1+ start)) (best #f))
              (cond
               ((and (< i end) (not (= (vector-ref breaks i) UC_BREAK_POSSIBLE)))
                (try (1+ i) best))
               ((fits? start i)
                (if (= i end)
                    (loop end (cons (substring str start end) lines))
                    (try (1+ i) i)))
               (else
                ;; If nothing fits, take the first break.
                (let ((cut (or best i)))
                  (loop cut (cons (substring str start cut) lines)))))))))
    (let loop ((start 0) (i 0) (lines '()))
      (cond
       ((= i n)
        (append lines
                (if (< start n) (split-paragraph start n) '())))
       ((= (vector-ref breaks i) UC_BREAK_MANDATORY)
        ;; The character at I is the newline, which is dropped.
        (loop (1+ i) (1+ i)
              (append lines
                      (if (= start i)
                          (list "")
                          (split-paragraph start i)))))
       (else
        (loop start (1+ i) lines))))))

(define (initialize)
  (set! %unistring-library (dynamic-link "libunistring"))
  (set! %u32-strwidth-c-function
    (pointer->procedure int
			(dynamic-func "u32_strwidth" %unistring-library)
			(list '* '*)))
  (set! %u32-possible-linebreaks
    (pointer->procedure void
			(dynamic-func "u32_possible_linebreaks" %unistring-library)
			(list '* size_t '* '*))))

(initialize)
