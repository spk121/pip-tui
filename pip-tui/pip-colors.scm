(define-module (pip-tui pip-colors)
  #:use-module (srfi srfi-1)
  #:use-module (ncurses curses)
  #:use-module (pip-tui pip-color-names)
  #:use-module (pip-tui typecheck)
  #:export (
	    *xterm-colors*
	    pip-green-level->color-index
	    
	    color-index-get-brightness
	    pip-green-level-get-brightness
	    pip-green-level-from-brightness

	    color-indices-get-color-pair-index
	    color-pairs-reset!
	    pip-green-levels-get-color-pair-index
	    palette-match
	    ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; These are the xterm 256 color palette

(define *xterm-colors*
  '(
    (0  #x000000)
    (1  #xcd0000)
    (2  #x00cd00)			; DefaultGreen
    (3  #xcdcd00)
    (4  #x0000ee)
    (5  #xcd00cd)
    (6  #x00cdcd)
    (7  #xe5e5e5)			; Default White

    (8  #x7f7f7f)
    (9  #xff0000)
    (10  #x00ff00)			; Default Bright Green
    (11  #xffff00)
    (12  #x5c5cff)
    (13  #xff00ff)
    (14  #x00ffff)
    (15  #xffffff)			; Default Bright White

    (16  #x000000)			; black
    (17  #x00005f)
    (18  #x000087)			; dark blue
    (19  #x0000af)
    (20  #x0000d7)			; medium blue
    (21  #x0000ff)			; blue
    (22  #x005f00)			; Green5F, Green5, dark green
    (23  #x005f5f)
    (24  #x005f87)
    (25  #x005faf)
    (26  #x005fd7)
    (27  #x005fff)
    (28  #x008700)			; Green87, Green4, green4
    (29  #x00875f)
    (30  #x008787)			; dark cyan
    (31  #x0087af)
    (32  #x0087d7)
    (33  #x0087ff)
    (34  #x00af00)			; GreenAF, Green3
    (35  #x00af5f)
    (36  #x00af87)
    (37  #x00afaf)
    (38  #x00afd7)
    (39  #x00afff)
    (40  #x00d700)			; GreenD7, Green2
    (41  #x00d75f)
    (42  #x00d787)
    (43  #x00d7af)
    (44  #x00d7d7)			; dark turquoise
    (45  #x00d7ff)
    (46  #x00ff00)			; GreenFF, Green1, green
    (47  #x00ff5f)
    (48  #x00ff87)			; spring green
    (49  #x00ffaf)
    (50  #x00ffd7)
    (51  #x00ffff)			; cyan
    (52  #x5f0000)
    (53  #x5f005f)
    (54  #x5f0087)
    (55  #x5f00af)
    (56  #x5f00d7)
    (57  #x5f00ff)
    (58  #x5f5f00)
    (59  #x5f5f5f)
    (60  #x5f5f87)
    (61  #x5f5faf)
    (62  #x5f5fd7)
    (63  #x5f5fff)
    (64  #x5f8700)
    (65  #x5f875f)
    (66  #x5f8787)
    (67  #x5f87af)
    (68  #x5f87d7)
    (69  #x5f87ff)
    (70  #x5faf00)
    (71  #x5faf5f)
    (72  #x5faf87)
    (73  #x5fafaf)
    (74  #x5fafd7)
    (75  #x5fafff)
    (76  #x5fd700)
    (77  #x5fd75f)
    (78  #x5fd787)
    (79  #x5fd7af)
    (80  #x5fd7d7)
    (81  #x5fd7ff)
    (82  #x5fff00)
    (83  #x5fff5f)			; LightGreen5F, LightGreen4
    (84  #x5fff87)
    (85  #x5fffaf)
    (86  #x5fffd7)
    (87  #x5fffff)
    (88  #x870000)			; dark red
    (89  #x87005f)
    (90  #x870087)			; dark magenta
    (91  #x8700af)
    (92  #x8700d7)
    (93  #x8700ff)
    (94  #x875f00)
    (95  #x875f5f)
    (96  #x875f87)
    (97  #x875faf)
    (98  #x875fd7)
    (99  #x875fff)
    (100 #x878700)
    (101 #x87875f)
    (102 #x878787)
    (103 #x8787af)
    (104 #x8787d7)
    (105 #x8787ff)
    (106 #x87af00)
    (107 #x87af5f)
    (108 #x87af87)
    (109 #x87afaf)
    (110 #x87afd7)
    (111 #x87afff)
    (112 #x87d700)
    (113 #x87d75f)
    (114 #x87d787)
    (115 #x87d7af)
    (116 #x87d7d7)
    (117 #x87d7ff)
    (118 #x87ff00)			; chartreuse
    (119 #x87ff5f)
    (120 #x87ff87)			; LightGreen87, LightGreen3
    (121 #x87ffaf)
    (122 #x87ffd7)			; aquamarine
    (123 #x87ffff)
    (124 #xaf0000)
    (125 #xaf005f)
    (126 #xaf0087)
    (127 #xaf00af)
    (128 #xaf00d7)
    (129 #xaf00ff)
    (130 #xaf5f00)
    (131 #xaf5f5f)
    (132 #xaf5f87)
    (133 #xaf5faf)
    (134 #xaf5fd7)
    (135 #xaf5fff)
    (136 #xaf8700)
    (137 #xaf875f)
    (138 #xaf8787)			; rosy brown
    (139 #xaf87af)
    (140 #xaf87d7)
    (141 #xaf87ff)			; medium purple
    (142 #xafaf00)
    (143 #xafaf5f)
    (144 #xafaf87)
    (145 #xafafaf)			; dark grey
    (146 #xafafd7)
    (147 #xafafff)
    (148 #xafd700)
    (149 #xafd75f)
    (150 #xafd787)
    (151 #xafd7af)
    (152 #xafd7d7)
    (153 #xafd7ff)
    (154 #xafff00)
    (155 #xafff5f)
    (156 #xafff87)
    (157 #xafffaf)			; LightGreenAF, LightGreen2
    (158 #xafffd7)
    (159 #xafffff)
    (160 #xd70000)
    (161 #xd7005f)
    (162 #xd70087)
    (163 #xd700af)
    (164 #xd700d7)
    (165 #xd700ff)
    (166 #xd75f00)
    (167 #xd75f5f)			; indian red
    (168 #xd75f87)
    (169 #xd75faf)
    (170 #xd75fd7)
    (171 #xd75fff)
    (172 #xd78700)
    (173 #xd7875f)
    (174 #xd78787)
    (175 #xd787af)
    (176 #xd787d7)
    (177 #xd787ff)
    (178 #xd7af00)
    (179 #xd7af5f)
    (180 #xd7af87)			; tan
    (181 #xd7afaf)
    (182 #xd7afd7)
    (183 #xd7afff)
    (184 #xd7d700)
    (185 #xd7d75f)
    (186 #xd7d787)
    (187 #xd7d7af)
    (188 #xd7d7d7)			; light grey
    (189 #xd7d7ff)
    (190 #xd7ff00)
    (191 #xd7ff5f)
    (192 #xd7ff87)
    (193 #xd7ffaf)
    (194 #xd7ffd7)			; LightGreenD7, LightGreen1
    (195 #xd7ffff)			; light cyan
    (196 #xff0000)			; red
    (197 #xff005f)
    (198 #xff0087)
    (199 #xff00af)
    (200 #xff00d7)
    (201 #xff00ff)			; magenta
    (202 #xff5f00)
    (203 #xff5f5f)
    (204 #xff5f87)
    (205 #xff5faf)			; hot pink
    (206 #xff5fd7)
    (207 #xff5fff)
    (208 #xff8700)			; dark orange
    (209 #xff875f)
    (210 #xff8787)
    (211 #xff87af)
    (212 #xff87d7)
    (213 #xff87ff)
    (214 #xffaf00)
    (215 #xffaf5f)
    (216 #xffaf87)
    (217 #xffafaf)
    (218 #xffafd7)
    (219 #xffafff)
    (220 #xffd700)			; gold
    (221 #xffd75f)
    (222 #xffd787)			; navajo white
    (223 #xffd7af)			; peach puff
    (224 #xffd7d7)
    (225 #xffd7ff)
    (226 #xffff00)			; yellow
    (227 #xffff5f)
    (228 #xffff87)
    (229 #xffffaf)
    (230 #xffffd7)			; light goldenrod yello
    (231 #xffffff)			; White

    (232 #x080808)
    (233 #x121212)
    (234 #x1c1c1c)
    (235 #x262626)
    (236 #x303030)
    (237 #x3a3a3a)
    (238 #x444444)
    (239 #x4e4e4e)
    (240 #x585858)
    (241 #x626262)
    (242 #x6c6c6c)			; dim gray
    (243 #x767676)
    (244 #x808080)
    (245 #x8a8a8a)
    (246 #x949494)
    (247 #x9e9e9e)
    (248 #xa8a8a8)			; dark grey
    (249 #xb2b2b2)			; grey
    (250 #xbcbcbc)
    (251 #xc6c6c6)
    (252 #xd0d0d0)			; light grey
    (253 #xdadada)
    (254 #xe4e4e4)
    (255 #xeeeeee)
    )
  )

(define PIP_GREEN_INDEX_COLOR_INDICES
  (list COLOR_INDEX_BLACK		; pip green index 0
	COLOR_INDEX_PIPGREEN5		; 1
	COLOR_INDEX_PIPGREEN4		; 2
	COLOR_INDEX_PIPGREEN3		; 3
	COLOR_INDEX_PIPGREEN2		; 4
	COLOR_INDEX_PIPGREEN1		; 5
	COLOR_INDEX_PIPLIGHTGREEN4	; 6
	COLOR_INDEX_PIPLIGHTGREEN3	; 7
	COLOR_INDEX_PIPLIGHTGREEN2	; 8
	COLOR_INDEX_PIPLIGHTGREEN1	; pip green index 9
	COLOR_INDEX_WHITE))		; pip green index 10

(define (color-index? x)
  (and (exact-integer? x) (<= 0 x 255)))

(define (check-color-index who x)
  (check-type who exact-integer? x "an exact integer")
  (check-range who color-index? x "a colour index from 0 to 255"))

(define (check-green-level who x)
  (check-type who exact-integer? x "an exact integer")
  (check-range who (lambda (x) (<= 0 x 10)) x "a pip green level from 0 to 10"))

(define (pip-green-level->color-index c)
  "Converts a pip green level (zero to ten)
to an xterm color number"
  (check-green-level "pip-green-level->color-index" c)
  (list-ref PIP_GREEN_INDEX_COLOR_INDICES c))


(define (rgb-to-brightness RGB)
  "Converts an RGB colorref #xRRGGBB into a brighness from 0.0 to 1.0"
  (let ((D (/ 1.0 255.0)))
     (let ((R (* D (ash (logand #xFF0000 RGB) -16)))
	   (G (* D (ash (logand #x00FF00 RGB) -8)))
	   (B (* D (logand #x0000FF RGB))))
       (+ (* R 0.3)
	  (* G 0.6)
	  (* B 0.1)))))

(define (rgb-to-xyz cR cG cB)
  "Converts from one color space to another"
  (let ((R (/ cR 255.0))
	(G (/ cG 255.0))
	(B (/ cB 255.0)))
    (define (transform1 X)
      (if (> X 0.04045)
	  (* (expt (/ (+ X 0.055) 1.055) 2.4) 100)
	  (* (/ X 12.92) 100)))
    (set! R (transform1 R))
    (set! G (transform1 G))
    (set! B (transform1 B))
    (list
     (+ (* R 0.4124) (* G 0.3576) (* B 0.1805))
     (+ (* R 0.2126) (* G 0.7152) (* B 0.0722))
     (+ (* R 0.0193) (* G 0.1192) (* B 0.9505)))))

(define (lab-f t)
  ;; CIELAB's f, as CIE 15 defines it: a cube root, and below
  ;; (6/29)^3 the straight line that meets it there with the same
  ;; slope, so that f is smooth and f(0) = 4/29, which makes black L* 0.
  (if (> t 216/24389)
      (expt t 1/3)
      (/ (+ (* 24389/27 t) 16) 116)))

(define (xyz-to-lab cX cY cZ)
  "Convert CIE XYZ, with Y from 0 to 100, to CIELAB (L* a* b*), with the
D65 white point."
  (let ((fx (lab-f (/ cX 95.047)))
        (fy (lab-f (/ cY 100.0)))
        (fz (lab-f (/ cZ 108.883))))
    (list (- (* 116 fy) 16)
          (* 500 (- fx fy))
          (* 200 (- fy fz)))))

(define (color-distance R1 G1 B1 R2 G2 B2)
 "Computes a metric of how similar two colors are. Anything
less that about 2.3 looks like the same color."
  (let* ((LAB1 (%rgb-to-lab R1 G1 B1))
	 (LAB2 (%rgb-to-lab R2 G2 B2)))
    (sqrt (+ (expt (- (first LAB1) (first LAB2)) 2)
	     (expt (- (second LAB1) (second LAB2)) 2)
	     (expt (- (third LAB1) (third LAB2)) 2)))))


(define (palette-match list-of-indices R G B)
  "Given a list of color indices into the xterm palette
and an R G B color, it returns the color index in the list
that most closely matches R G B."
  (check-type "palette-match" list? list-of-indices "a list")
  (for-each (lambda (i) (check-color-index "palette-match" i)) list-of-indices)
  (for-each (lambda (c)
              (check-type "palette-match" real? c "a real number")
              (check-range "palette-match" (lambda (c) (<= 0 c 255)) c
                           "from 0 to 255"))
            (list R G B))
  (let ((best
	  (fold
	   (lambda (idx prev)
	     ;; IDX is the current color index
	     ;; PREV is (best-color-distance best-match-index deltaR deltaG deltaB)
	     (let* ((C2 (cadr (list-ref *xterm-colors* idx)))
		    (R2 (ash (logand #xFF0000 C2) -16))
		    (G2 (ash (logand #x00FF00 C2) -8))
		    (B2 (logand #x0000FF C2))
		    (dist (%color-distance R G B R2 G2 B2)))
	       (if (< dist (car prev))
		   (list dist idx (- R2 R) (- G2 G) (- B2 B))
		   prev)))
	   '(10000000 0 255 255 255)			; (best-color-index . best-match-index)
	   list-of-indices)))
    (values (second best) (third best) (fourth best) (fifth best))))

(define (color-index-get-brightness idx)
  "Returns an intensity between 0.0 (black) and 1.0 (white)"
  (check-color-index "color-index-get-brightness" idx)
  (rgb-to-brightness (cadr (list-ref *xterm-colors* idx))))

(define (pip-green-level-get-brightness i)
  "Converts a pip green level to a brightness value between 0.0 and
1.0"
  (rgb-to-brightness (cadr (list-ref *xterm-colors* (pip-green-level->color-index i)))))

(define (pip-green-level-from-brightness B)
  "Converts a brightness level between 0.0 and 1.0 to a pip green
level from 0 to 10: the brightest level no brighter than B, or 0."
  (check-type "pip-green-level-from-brightness" real? B "a real number")
  (let loop ((i 1))
    (if (and (<= i 10) (>= B (pip-green-level-get-brightness i)))
	(loop (1+ i))
	(1- i))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; COLOR PAIR MANAGER


;; The colour pairs made so far: a hash table from 256 * background +
;; foreground to the ncurses colour pair.  An image can need a thousand
;; pairs, so they are looked up by hash.
(define *color-pairs* (make-hash-table))
(define *next-avail-color-pair* 1)
;; The pairs made, as (KEY . PAIR), for finding the nearest when no
;; more can be made.
(define *made-pairs* '())

(define *xterm-rgb*
  (let ((v (make-vector 256 0)))
    (for-each (lambda (e) (vector-set! v (car e) (cadr e))) *xterm-colors*)
    v))

(define (rgb-distance2 a b)
  (let ((d (lambda (shift) (- (logand #xff (ash a (- shift)))
                              (logand #xff (ash b (- shift)))))))
    (+ (expt (d 16) 2) (expt (d 8) 2) (expt (d 0) 2))))

(define (nearest-made-pair fg bg)
  ;; The pair already made whose colours are nearest FG and BG.
  (let ((fg-rgb (vector-ref *xterm-rgb* fg))
        (bg-rgb (vector-ref *xterm-rgb* bg)))
    (let loop ((made *made-pairs*) (best 0) (best-d #f))
      (if (null? made)
          best
          (let* ((key (caar made))
                 (d (+ (rgb-distance2 fg-rgb (vector-ref *xterm-rgb* (logand key 255)))
                       (rgb-distance2 bg-rgb (vector-ref *xterm-rgb* (ash key -8))))))
            (if (or (not best-d) (< d best-d))
                (loop (cdr made) (cdar made) d)
                (loop (cdr made) best best-d)))))))

(define (color-indices-get-color-pair-index fg-color-index bg-color-index)
  "Given foreground and background xterm color indices, it returns
the color pair index associated with this pair.  The pair is made the
first time it is asked for.  When ncurses can make no more pairs, it
returns the pair already made whose colours are nearest."
  (check-color-index "color-indices-get-color-pair-index" fg-color-index)
  (check-color-index "color-indices-get-color-pair-index" bg-color-index)
  (let ((key (+ fg-color-index (* 256 bg-color-index))))
    (or (hashv-ref *color-pairs* key)
        (let ((pair (if (and (< *next-avail-color-pair* (color-pairs))
                             ;; guile-ncurses takes pairs up to 32767,
                             ;; and throws past that.
                             (false-if-exception
                              (init-pair! *next-avail-color-pair*
                                          fg-color-index bg-color-index)))
                        (let ((p *next-avail-color-pair*))
                          (set! *next-avail-color-pair* (1+ p))
                          (set! *made-pairs* (acons key p *made-pairs*))
                          p)
                        (nearest-made-pair fg-color-index bg-color-index))))
          (hashv-set! *color-pairs* key pair)
          pair))))

(define (color-pairs-reset!)
  "Forget the colour pairs made so far.  Colour pairs belong to an
ncurses screen, so call this after making a new screen with newterm."
  (set! *color-pairs* (make-hash-table))
  (set! *made-pairs* '())
  (set! *next-avail-color-pair* 1))

(define (pip-green-levels-get-color-pair-index fg bg)
  "Given foreground and background pip green levels, it returns
the color pair index associated with this pair of green levels."
  (check-green-level "pip-green-levels-get-color-pair-index" fg)
  (check-green-level "pip-green-levels-get-color-pair-index" bg)
  (color-indices-get-color-pair-index
   (pip-green-level->color-index fg)
   (pip-green-level->color-index bg)))


(load-extension "libguile-piptui" "pip_colors_init")
