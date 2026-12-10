(use-modules (srfi srfi-64) (pip-tui hotspot))

(test-begin "hotspot")

(define spots (hotspots-from-string-list '("go [north] or" "[south" "east] now")))

(test-equal "two hotspots" 2 (length spots))

(let ((h (car spots)))
  (test-equal "single-line start" '(0 3)
    (list (hotspot-get-start-y h) (hotspot-get-start-x h)))
  (test-equal "single-line end" '(0 10)
    (list (hotspot-get-end-y h) (hotspot-get-end-x h)))
  (test-assert "inside" (in-hotspot? h 0 5))
  (test-assert "left of" (not (in-hotspot? h 0 2)))
  (test-assert "right of" (not (in-hotspot? h 0 11)))
  (test-assert "other line" (not (in-hotspot? h 1 5))))

(let ((h (cadr spots)))
  (test-assert "wrapped: first line" (in-hotspot? h 1 3))
  (test-assert "wrapped: second line" (in-hotspot? h 2 2))
  (test-assert "wrapped: past end" (not (in-hotspot? h 2 7))))

(test-error "hotspots come from a list of strings" #t
  (hotspots-from-string-list '("a" 1)))
(test-error "in-hotspot? takes a hotspot" #t (in-hotspot? 'h 0 0))
(test-error "and a place of integers" #t (in-hotspot? (car spots) 0 'x))
(test-error "a hotspot's places are not negative" #t (hotspot-new -1 0 0 0 0 0 '("x")))
(test-error "nor end before they start" #t (hotspot-new 2 0 0 1 0 0 '("x")))
(test-error "same-line end cell is not before start" #t
  (hotspot-new 0 8 2 0 2 8 '("x")))
(test-error "same-line end codepoint is not before start" #t
  (hotspot-new 0 2 8 0 8 2 '("x")))
(test-assert "same-line endpoints may be equal"
  (in-hotspot? (hotspot-new 0 2 3 0 2 3 '("x")) 0 2))
(test-assert "wrapped endpoints may have smaller cell and codepoint positions"
  (hotspot? (hotspot-new 0 8 8 1 2 2 '("x" "y"))))

(test-end "hotspot")
