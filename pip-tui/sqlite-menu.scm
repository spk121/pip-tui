;;; (pip-tui sqlite-menu) -- show the result of a database query in a menu

;;; This module fills list menus, description menus and info menus from
;;; SQLite queries, with guile-sqlite3, and keeps them up to date as the
;;; database changes.
;;;
;;; A query for a menu returns one or two columns:
;;;
;;;   one column     each row is an entry's label
;;;   two columns    each row is a key, in the first column, and a
;;;                  value.  A description or info menu shows both.  A
;;;                  plain list menu shows the value, and keeps the key
;;;                  as the entry's #:data, so that the program can
;;;                  tell which row was chosen.
;;;
;;; Values are shown as text: numbers as Scheme writes them, NULL as an
;;; empty string, and a blob as an SQL blob literal, such as X'00FF'.
;;;
;;; The query's parameters are given after it, as for
;;; sqlite-bind-arguments: positional values in order, and named ones
;;; as a keyword and a value.
;;;
;;;   (tui-list-menu-populate! menu db
;;;                            "select name, weight from items where weight < ?"
;;;                            10)
;;;
;;; tui-list-menu-populate! replaces the menu's entries with the
;;; result, with the cursor on the first.  tui-list-menu-sync! runs the
;;; query again and updates the entries as new contents of the same
;;; list: the cursor stays on the row it was on, matched by key, and the
;;; menu stays scrolled where it was.
;;;
;;; To keep a menu up to date by itself, attach the query to it with
;;; tui-list-menu-attach-query!, and add the action that
;;; tui-list-menu-refresh-action returns to the action map.  On idle
;;; events, at most once each interval, it asks SQLite whether the
;;; database has changed, either through this connection or by another
;;; program, and if so syncs the menu.  tui-list-menu-refresh! does the
;;; same at once.

(define-module (pip-tui sqlite-menu)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (sqlite3)
  #:use-module (pip-tui time)
  #:use-module (pip-tui event)
  #:use-module (pip-tui action)
  #:use-module (pip-tui tui-list-menu)
  #:use-module (pip-tui typecheck)
  #:export (sqlite-value->string
            sqlite-query-rows
            sqlite-data-version
            tui-list-menu-populate!
            tui-list-menu-sync!
            tui-list-menu-attach-query!
            tui-list-menu-query
            tui-list-menu-refresh!
            tui-list-menu-refresh-action))

(define (sqlite-value->string v)
  "Return the text that shows V, a value from a column of a query."
  (cond
   ((string? v) v)
   ((number? v) (number->string v))
   ((not v) "")
   ((bytevector? v)
    (format #f "X'~:@(~{~2,'0x~}~)'" (bytevector->u8-list v)))
   (else (format #f "~a" v))))

(define (check-query who db sql)
  (check-type who sqlite-db? db "a database")
  (check-type who string? sql "a string"))

(define (check-menu who M)
  (check-type who tui-list-menu? M "a list menu"))

(define (sqlite-query-rows db sql . args)
  "Run the query SQL on the database DB, with ARGS for its parameters,
and return its rows: for one column, a list of strings, and for two, a
list of pairs of strings, a key and a value.  Any other number of
columns is an error."
  (check-query "sqlite-query-rows" db sql)
  (let ((stmt (sqlite-prepare db sql #:cache? #t)))
    (dynamic-wind
      (const #t)
      (lambda ()
        (let ((columns (vector-length (sqlite-column-names stmt))))
          (unless (memv columns '(1 2))
            (scm-error 'wrong-type-arg "sqlite-query-rows"
                       "A query for a menu must return one or two columns, not ~a: ~s"
                       (list columns sql) (list sql)))
          (apply sqlite-bind-arguments stmt args)
          (sqlite-map (lambda (row)
                        (if (= columns 1)
                            (sqlite-value->string (vector-ref row 0))
                            (cons (sqlite-value->string (vector-ref row 0))
                                  (sqlite-value->string (vector-ref row 1)))))
                      stmt)))
      (lambda ()
        ;; A cached statement is only reset, ready for next time.
        (sqlite-finalize stmt)))))

(define (rows->entries M rows)
  "Make entries for the menu M from ROWS."
  (map (lambda (row)
         (cond
          ((string? row) row)
          ((tui-description-menu? M) row)
          (else (list (cdr row) #:data (car row)))))
       rows))

(define (tui-list-menu-populate! M db sql . args)
  "Replace the entries of the menu M with the rows of the query SQL on
the database DB, with ARGS for its parameters, and put the cursor on
the first.  Return the number of entries."
  (check-menu "tui-list-menu-populate!" M)
  (let ((rows (apply sqlite-query-rows db sql args)))
    (tui-list-menu-set-entries! M (rows->entries M rows))
    (length rows)))

(define (tui-list-menu-sync! M db sql . args)
  "Run the query SQL on the database DB again, with ARGS for its
parameters, and update the entries of the menu M with its rows, as for
tui-list-menu-update-entries!: the cursor stays on the row it was on,
and the menu stays scrolled where it was.  Return the number of
entries."
  (check-menu "tui-list-menu-sync!" M)
  (let ((rows (apply sqlite-query-rows db sql args)))
    (tui-list-menu-update-entries! M (rows->entries M rows))
    (length rows)))

(define (sqlite-data-version db)
  "Return a value that changes whenever the database DB changes, either
through this connection or through another one."
  (check-type "sqlite-data-version" sqlite-db? db "a database")
  (list (vector-ref (sqlite-step-and-reset
                     (sqlite-prepare db "pragma data_version" #:cache? #t))
                    0)
        (vector-ref (sqlite-step-and-reset
                     (sqlite-prepare db "select total_changes()" #:cache? #t))
                    0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Queries attached to menus

;; The query attached to a menu: the database, the SQL, its arguments,
;; and the data version when the menu was last filled.
(define menu-query (make-object-property))

(define (tui-list-menu-attach-query! M db sql . args)
  "Attach the query SQL on the database DB, with ARGS for its
parameters, to the menu M, and fill the menu with its rows.
tui-list-menu-refresh! and tui-list-menu-refresh-action keep it up to
date.  Return the number of entries."
  (check-menu "tui-list-menu-attach-query!" M)
  (check-query "tui-list-menu-attach-query!" db sql)
  (let ((version (sqlite-data-version db)))
    (set! (menu-query M) (list db sql args (baseline db version)))
    (apply tui-list-menu-populate! M db sql args)))

(define (tui-list-menu-query M)
  "Return the query attached to the menu M, as a list of the database,
the SQL and its arguments, or #f if none is."
  (match (menu-query M)
    ((db sql args version) (list db sql args))
    (#f #f)))

(define (baseline db version)
  ;; The data version to compare later ones with.  Inside a
  ;; transaction there is none: the menu may show changes that a
  ;; ROLLBACK will undo without changing the data version, so the menu
  ;; is synced again at the next refresh.
  (and (sqlite-autocommit? db) version))

(define* (tui-list-menu-refresh! M #:key force?)
  "If the database of the query attached to the menu M has changed
since the menu was last filled, or if FORCE? is true, sync the menu
with the query.  Return #t if it was synced.  A menu filled while a
transaction was open is synced at every refresh, until one happens
outside a transaction, since a ROLLBACK cannot be noticed."
  (match (menu-query M)
    ((db sql args version)
     (let ((now-version (sqlite-data-version db)))
       (and (or force? (not (equal? version now-version)))
            (begin
              (apply tui-list-menu-sync! M db sql args)
              (set! (menu-query M) (list db sql args (baseline db now-version)))
              #t))))
    (#f #f)))

(define* (tui-list-menu-refresh-action #:key (interval 1))
  "Return an action that, on idle events, refreshes its target menu, as
tui-list-menu-refresh! does, at most once every INTERVAL seconds.
Add it to the action map with the menu as its target; one action may
serve several menus."
  (check-type "tui-list-menu-refresh-action" real? interval "a real number")
  (check-range "tui-list-menu-refresh-action" non-negative-real? interval
               "0 or more")
  ;; The time of each menu's last check.
  (let ((last (make-weak-key-hash-table)))
    (action-new "tui-list-menu-refresh" #t '()
                (lambda (M event state)
                  (when (idle-event? event)
                    (let ((t (now))
                          (then (hashq-ref last M)))
                      (when (or (not then) (>= (- t then) interval))
                        (hashq-set! last M t)
                        (tui-list-menu-refresh! M))))
                  #f)
                #f)))
