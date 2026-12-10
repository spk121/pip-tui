;;; Tests of (pip-tui tui-menubar).

(use-modules (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui action)
             (pip-tui event)
             (pip-tui action-map)
             (pip-tui tui-widget)
             (pip-tui tui-menubar))

(test-begin "tui-menubar")

(with-test-screen (10 40)
  (let ([m (tui-menubar-new 0 0 1 40
                            #:key-label-alist '((#\x . "INSPECT") (#\r . "DROP")))])
    (test-equal "keys and labels on one line" "x) INSPECT  r) DROP"
      (screen-line 0))
    (take-symbolic-actions!)
    (test-equal "a listed key is used" #t (press m #\r))
    (test-equal "and reported with its label and the menubar"
      (list (list 'menubar-keypress #\r "DROP" m))
      (take-symbolic-actions!))
    (test-equal "another key is not used" #f (press m #\q))
    (test-equal "and not reported" '() (take-symbolic-actions!))
    (tui-menubar-set-key-label-alist! m `((,(key-f 1) . "HELP") (#\q . "QUIT")))
    (test-equal "the keys can be changed; key codes show their names"
      "KEY_F(1)) HELP  q) QUIT" (screen-line 0))
    (test-equal "a key code works as a key" #t (press m (key-f 1)))
    (test-equal "the old keys no longer do" #f (press m #\x))))

(with-test-screen (10 40)
  (let ([m (tui-menubar-new 0 0 3 30 #:border-type 'border-light
                            #:horizontal-alignment 'center
                            #:key-label-alist '((#\q . "QUIT")))])
    (test-equal "bordered and centred"
      '("┌────────────────────────────┐"
        "│          q) QUIT           │"
        "└────────────────────────────┘")
      (screen-region 0 0 3 30))))

;; With focus, the menubar still gets keys that the focused widget
;; does not use, as it is not focusable itself.
(with-test-screen (10 40)
  (let ([m (tui-menubar-new 0 0 1 20 #:key-label-alist '((#\q . "QUIT")))]
        [amap (action-map-new '())]
        [seen '()])
    (action-map-add-action! amap
                            (action-new "focused" #t #f
                                        (lambda (target event state)
                                          (when (kbd-event? event)
                                            (set! seen (cons 'focused seen)))
                                          #f)
                                        #f)
                            'other)
    (action-map-add-focusable! amap 'other)
    (action-map-add-action! amap (widget-action-handler) m)
    (take-symbolic-actions!)
    (test-equal "the menubar gets a key the focused widget did not use"
      #t (press amap #\q))
    (test-equal "after the focused widget saw it" '(focused) seen)
    (test-equal "reported" '(menubar-keypress)
      (map car (take-symbolic-actions!)))))

(with-test-screen (5 30)
  (let ([key (lambda (thunk)
               (catch #t (lambda () (thunk) 'no-error)
                 (lambda (k . args) k)))]
        [m (tui-menubar-new 0 0 1 30 #:key-label-alist '((#\x . "SLEEP")))])
    (test-equal "a menubar's keys and labels are an alist" 'wrong-type-arg
      (key (lambda () (tui-menubar-set-key-label-alist! m '(#\x "SLEEP")))))
    (test-equal "and are kept" '((#\x . "SLEEP")) (tui-menubar-key-label-alist m))))

(test-end "tui-menubar")
