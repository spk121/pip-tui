;; A description menu that shows a database table and keeps up to date
;; with it.  The menu shows "select name, weight from items", and
;; checks the database for changes once a second.
;;
;;   a  add an item    d  delete the current item    q  quit
;;
;; Give a file name to keep the database in that file:
;;
;;   ./uninstalled-env guile examples/sqlite-menu-demo.scm /tmp/inv.db
;;
;; Then changes made to it by another program, such as
;;
;;   sqlite3 /tmp/inv.db "insert into items values ('Joy', 0.1)"
;;
;; show up in the menu within a second.  Needs guile-sqlite3.

(use-modules (ncurses curses)
             (sqlite3)
             (pip-tui pip-color-names)
             (pip-tui event)
             (pip-tui action)
             (pip-tui action-map)
             (pip-tui tui-action)
             (pip-tui tui-widget)
             (pip-tui tui-list-menu)
             (pip-tui tui-menubar)
             (pip-tui sqlite-menu))

(define db
  (sqlite-open (if (> (length (command-line)) 1)
                   (cadr (command-line))
                   ":memory:")))
(sqlite-exec db "create table if not exists items (name text primary key, weight)")
(when (null? (sqlite-query-rows db "select name from items"))
  (sqlite-exec db "insert into items values ('Syrette', 0.5), ('RadFlush', 0.5),
                                            ('Energy cell', 4), ('Bobby pin', 0)"))

(setlocale LC_ALL "")
(define mainwin (initscr))
(start-color!)
(cbreak!)
(noecho!)
(keypad! mainwin #t)
(curs-set 0)

(define inventory
  (tui-description-menu-new 0 0 1 1 '()
                            #:layout (lambda (lines cols)
                                       (list 0 0 (- lines 3) cols))
                            #:border-type 'border-light
                            #:horizontal-padding 1
                            #:border-color COLOR_INDEX_PIPGREEN4))
(tui-list-menu-attach-query! inventory db
                             "select name, weight from items order by name")

(define menubar
  (tui-menubar-new 0 0 1 1
                   #:layout (lambda (lines cols) (list (- lines 3) 0 3 cols))
                   #:border-type 'border-light
                   #:horizontal-alignment 'center
                   #:key-label-alist '((#\a . "ADD") (#\d . "DELETE")
                                       (#\q . "QUIT"))))

(define amap (action-map-new '()))
(action-map-add-action! amap (widget-action-handler) inventory)
(action-map-add-action! amap (widget-action-handler) menubar)
(action-map-add-action! amap (tui-list-menu-refresh-action) inventory)
(action-map-add-focusable! amap inventory)

(define new-items
  '("Joy" "Mindrex" "Bulk-Up" "Dolax" "Iodex" "Frenzy" "Fizz-Cola"
    "Purified Water" "Canned Meat" "Frosted Crunchies"))

(define (add-item!)
  ;; Add the first of new-items not already in the table.
  (let ((have (sqlite-query-rows db "select name from items")))
    (let loop ((names new-items))
      (cond ((null? names) #f)
            ((member (car names) have) (loop (cdr names)))
            (else
             (let ((stmt (sqlite-prepare db "insert into items values (?, ?)")))
               (sqlite-bind-arguments stmt (car names) (/ (1+ (random 20)) 10.))
               (sqlite-step stmt)
               (sqlite-finalize stmt)))))))

(define (delete-item!)
  (let ((i (tui-list-menu-current inventory)))
    (when i
      (let ((stmt (sqlite-prepare db "delete from items where name = ?")))
        (sqlite-bind-arguments stmt (tui-list-menu-label inventory i))
        (sqlite-step stmt)
        (sqlite-finalize stmt)))))

(define (on-symbolic event)
  (let ((data (event-get-data event)))
    (when (eq? (car data) 'menubar-keypress)
      (case (cadr data)
        ((#\q) (enqueue-symbolic-action 'main-loop-break #f))
        ((#\a) (add-item!))
        ((#\d) (delete-item!))))
    #f))

(action-map-add-action!
 amap
 (action-new "demo" #t #f
             (lambda (target event state)
               (and (symbolic-event? event) (on-symbolic event)))
             #f)
 #f)

(main-loop amap)
(endwin)
(sqlite-close db)
