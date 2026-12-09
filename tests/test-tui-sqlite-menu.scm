;;; Tests of (pip-tui sqlite-menu).  They need guile-sqlite3, and are
;;; skipped without it.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ncurses curses)
             (tests screen)
             (pip-tui time)
             (pip-tui event)
             (pip-tui action)
             (pip-tui tui-list-menu))

(test-begin "tui-sqlite-menu")

(define have-sqlite?
  (let ((iface (false-if-exception (resolve-interface '(sqlite3)))))
    (and iface (module-defined? iface 'sqlite-autocommit?))))

(if have-sqlite?
    (load "sqlite-menu-tests.scm")
    (begin
      (test-skip 1)
      (test-assert "guile-sqlite3 with sqlite-autocommit? is not installed" #f)))

(test-end "tui-sqlite-menu")
