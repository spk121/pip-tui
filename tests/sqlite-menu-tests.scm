;;; The tests of (pip-tui sqlite-menu), loaded by
;;; test-tui-sqlite-menu.scm when guile-sqlite3 is installed.

(use-modules (sqlite3) (pip-tui sqlite-menu))

(define (new-db)
  (let ((db (sqlite-open ":memory:")))
    (sqlite-exec db "create table items (id integer primary key, name text, weight);
                     insert into items values (1, 'Stimpak', 0.5),
                                              (2, 'RadAway', 0.5),
                                              (3, 'Fusion core', 4),
                                              (4, 'Bobby pin', 0)")
    db))

(define (labels M) (tui-list-menu-labels M))

(define (entries-of M)
  (map (lambda (i)
         (list (tui-list-menu-label M i)
               (tui-list-menu-value M i)
               (tui-list-menu-data M i)))
       (iota (tui-list-menu-length M))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Values and rows

(test-equal "values are shown as text"
  '("Jet" "3" "2.5" "" "X'00FF'")
  (map sqlite-value->string (list "Jet" 3 2.5 #f #vu8(0 255))))

(let ((db (new-db)))
  (test-equal "one column gives strings"
    '("Bobby pin" "Fusion core" "RadAway" "Stimpak")
    (sqlite-query-rows db "select name from items order by name"))
  (test-equal "two columns give keys and values"
    '(("1" . "Stimpak") ("2" . "RadAway"))
    (sqlite-query-rows db "select id, name from items where id <= 2 order by id"))
  (test-equal "values of every type are shown as text"
    '(("4" . "0") ("Fusion core" . "4") ("x" . "") ("y" . "X'01'"))
    (sqlite-query-rows db "select 4, 0 union all select 'Fusion core', 4
                           union all select 'x', null
                           union all select 'y', x'01'"))
  (test-equal "a query with no rows gives none"
    '() (sqlite-query-rows db "select name from items where 0"))
  (test-equal "positional parameters"
    '("Fusion core")
    (sqlite-query-rows db "select name from items where weight > ?" 1))
  (test-equal "named parameters"
    '("Bobby pin")
    (sqlite-query-rows db "select name from items where weight < :most" #:most 0.1))
  (test-equal "three columns are refused"
    'wrong-type-arg
    (catch #t
      (lambda () (sqlite-query-rows db "select id, name, weight from items"))
      (lambda (key . args) key)))
  (test-equal "the statement is still usable after a refused query"
    '("Stimpak")
    (sqlite-query-rows db "select name from items where id = 1"))
  (sqlite-close db))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Filling menus

(with-test-screen (12 40)
  (let ((db (new-db))
        (m (tui-list-menu-new 0 0 5 20 '())))
    (test-equal "populate! returns the number of entries" 4
      (tui-list-menu-populate! m db "select name from items order by id"))
    (test-equal "a list menu shows one column"
      '("Stimpak" "RadAway" "Fusion core" "Bobby pin") (labels m))
    (test-equal "and it is drawn"
      '("Stimpak" "RadAway" "Fusion core" "Bobby pin")
      (map string-trim-right (screen-region 0 0 4 20)))
    (tui-list-menu-populate! m db "select id, name from items order by id")
    (test-equal "a list menu shows the value of two columns, with the key as data"
      '(("Stimpak" #f "1") ("RadAway" #f "2") ("Fusion core" #f "3") ("Bobby pin" #f "4"))
      (entries-of m))
    (sqlite-close db)))

(with-test-screen (12 40)
  (let ((db (new-db))
        (m (tui-description-menu-new 0 0 5 30 '())))
    (tui-list-menu-populate! m db "select name, weight from items order by id")
    (test-equal "a description menu shows keys and values"
      '(("Stimpak" "0.5" #f) ("RadAway" "0.5" #f)
        ("Fusion core" "4" #f) ("Bobby pin" "0" #f))
      (entries-of m))
    (sqlite-close db)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Syncing

(with-test-screen (12 40)
  (let ((db (new-db))
        (m (tui-list-menu-new 0 0 5 20 '())))
    (tui-list-menu-populate! m db "select id, name from items order by name")
    (tui-list-menu-set-current! m "RadAway")
    (take-symbolic-actions!)
    (sqlite-exec db "insert into items values (5, 'Jet', 0.1);
                     update items set name = 'Rad-Away' where id = 2")
    (test-equal "sync! returns the number of entries" 5
      (tui-list-menu-sync! m db "select id, name from items order by name"))
    (test-equal "sync! shows the new rows"
      '("Bobby pin" "Fusion core" "Jet" "Rad-Away" "Stimpak") (labels m))
    (test-equal "sync! keeps the cursor on its row, by key" "Rad-Away"
      (tui-list-menu-current-label m))
    (test-equal "and says that its label changed" '(list-menu-change)
      (map car (take-symbolic-actions!)))
    (sqlite-close db)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Changes

(let ((db (new-db)))
  (let ((before (sqlite-data-version db)))
    (test-equal "the data version stays the same without changes"
      before (sqlite-data-version db))
    (sqlite-exec db "delete from items where id = 4")
    (test-assert "a change through this connection changes the data version"
      (not (equal? before (sqlite-data-version db)))))
  (sqlite-close db))

(let* ((file (string-copy "/tmp/pip-tui-sqlite-XXXXXX"))
       (port (mkstemp! file)))
  (close port)
  (let ((one (sqlite-open file))
        (two (sqlite-open file)))
    (sqlite-exec one "create table t (x)")
    (let ((before (sqlite-data-version two)))
      (sqlite-exec one "insert into t values (1)")
      (test-assert "a change through another connection changes the data version"
        (not (equal? before (sqlite-data-version two)))))
    (sqlite-close one)
    (sqlite-close two))
  (delete-file file))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Attached queries

(with-test-screen (12 40)
  (let ((db (new-db))
        (m (tui-description-menu-new 0 0 6 30 '())))
    (test-equal "attach-query! fills the menu" 3
      (tui-list-menu-attach-query! m db "select name, weight from items where weight < ? order by name" 1))
    (test-equal "tui-list-menu-query gives the query"
      (list db "select name, weight from items where weight < ? order by name" '(1))
      (tui-list-menu-query m))
    (test-equal "refresh! does nothing without changes" #f
      (tui-list-menu-refresh! m))
    (sqlite-exec db "insert into items values (5, 'Jet', 0.1)")
    (test-equal "refresh! syncs after a change" #t
      (tui-list-menu-refresh! m))
    (test-equal "with the query's parameters"
      '("Bobby pin" "Jet" "RadAway" "Stimpak") (labels m))
    (test-equal "then does nothing again" #f (tui-list-menu-refresh! m))
    (test-equal "unless forced" #t (tui-list-menu-refresh! m #:force? #t))
    (test-equal "a menu with no query is not refreshed" #f
      (tui-list-menu-refresh! (tui-list-menu-new 7 0 3 10 '())))

    ;; The refresh action checks at most once a second, by the
    ;; current clock.
    (let* ((t 100.0)
           (action (tui-list-menu-refresh-action #:interval 1))
           (idle (lambda ()
                   (parameterize ((current-clock (lambda () t)))
                     (action-activate action m (idle-event-new t 0.01))))))
      (idle)
      (sqlite-exec db "insert into items values (6, 'Mentats', 0.1)")
      (set! t 100.5)
      (idle)
      (test-equal "the refresh action waits for its interval"
        '("Bobby pin" "Jet" "RadAway" "Stimpak") (labels m))
      (set! t 101.2)
      (idle)
      (test-equal "then refreshes the menu"
        '("Bobby pin" "Jet" "Mentats" "RadAway" "Stimpak") (labels m)))
    (sqlite-close db)))

;; A change shown inside a transaction, then rolled back.  ROLLBACK
;; changes neither data_version nor total_changes.
(with-test-screen (12 40)
  (let ((db (new-db))
        (m (tui-list-menu-new 0 0 6 30 '())))
    (tui-list-menu-attach-query! m db "select name from items order by id")
    (sqlite-exec db "begin; update items set name = 'Psycho' where id = 1")
    (test-equal "a refresh inside a transaction shows its changes" #t
      (tui-list-menu-refresh! m))
    (test-equal "the changed entry" "Psycho" (car (labels m)))
    (sqlite-exec db "rollback")
    (test-equal "a refresh after ROLLBACK syncs again" #t
      (tui-list-menu-refresh! m))
    (test-equal "and undoes them" "Stimpak" (car (labels m)))
    (test-equal "after which nothing changes" #f (tui-list-menu-refresh! m))
    (sqlite-close db)))

;; One refresh action serving two menus.
(with-test-screen (12 40)
  (let* ((db (new-db))
         (a (tui-list-menu-new 0 0 6 15 '()))
         (b (tui-list-menu-new 0 20 6 15 '()))
         (t 100.0)
         (action (tui-list-menu-refresh-action #:interval 1))
         (idle (lambda (m)
                 (parameterize ((current-clock (lambda () t)))
                   (action-activate action m (idle-event-new t 0.01))))))
    (tui-list-menu-attach-query! a db "select name from items where id < 3 order by id")
    (tui-list-menu-attach-query! b db "select name from items where id >= 3 order by id")
    (idle a) (idle b)
    (sqlite-exec db "insert into items values (7, 'Buffout', 1)")
    (set! t 101.2)
    (idle a) (idle b)
    (test-equal "one action refreshes each of its menus"
      '("Fusion core" "Bobby pin" "Buffout") (labels b))
    (sqlite-close db)))
