# pip-tui

This project is pre-alpha: the API will change and it is not ready for
use in other programs. See [NEWS](NEWS) for what changed, and
[PLAN.md](PLAN.md) for the plan it follows.

This project is some widgets for a text user interface inspired by the
fictional computer from the Fallout video games, and a basic
application written in those widgets. The widget API is in the GNU
Guile dialect of Scheme.  The code is a mixture of GNU Guile dialect
of Scheme and of C.

See [PLAN.md](PLAN.md) for the prioritized plan to finish the project
and for how the framework works.

## Requirements

* Guile 3.0
* guile-ncurses 3.2 or later, built against **ncursesw** (wide
  characters), for the widgets. Not needed for `make core`.
* libunistring and fribidi
* libpulse, optional: without it, programs run without sound
* libsndfile and libsamplerate, optional, for the new audio engine
  `(pip-tui audio)`, which also needs libpulse to make sound
* libpng, optional, for `(pip-tui image)`, which loads PNGs and
  draws them with sextant block characters (U+1FB00 to U+1FB3B)
* guile-sqlite3, optional, for `make sqlite`: a version with the fixes
  in github.com/spk121/guile-sqlite3, not yet released
* A terminal with 256 colours and a UTF-8 locale (for example
  `LC_ALL=C.UTF-8`)

`(pip-tui gpsd)` talks to gpsd, if one is running, over TCP; it needs
no gpsd library. Later phases are planned to use an external player
such as mpv (streaming audio).

### guile-ncurses

Distributions may not package guile-ncurses for Guile 3.0, in which
case build it from source. Check that it links against the wide
library, or every box-drawing and block character prints as `M-b~V~H`:

```sh
ldd $(guile -c '(display (%site-ccache-dir))')/../extensions/libguile-ncurses.so | grep ncurses
```

should show `libncursesw` (adjust the path if guile-ncurses is
installed under another prefix). Older guile-ncurses sources turned wide
characters *off* when given `--with-ncursesw`; with those, leave the
option out and `configure` finds ncursesw by itself.

## Building

```sh
make              # core, TUI, audio and image modules, and sqlite if found
make core         # only the modules that don't need guile-ncurses
make audio        # audio modules, with sound if libpulse is installed
make sqlite       # database menus (needs guile-sqlite3)
make check        # unit tests
make check-core   # only the tests that don't need guile-ncurses
make install      # install the core and TUI modules
make dist         # make pip-tui-VERSION.tgz
```

`uninstalled-env` runs a program against the build tree without
installing it:

```sh
LC_ALL=C.UTF-8 ./uninstalled-env guile examples/tui-focus-demo.scm
```

### Continuous integration

On each push to master and each pull request, GitHub Actions
(`.github/workflows/ci.yml`) builds the image of `ci/Dockerfile`:
Ubuntu 24.04 with every library above, guile-ncurses and guile-sqlite3
built from the heads of github.com/spk121/guile-ncurses and
github.com/spk121/guile-sqlite3, a PulseAudio server, ffmpeg and tmux.
In it, `ci/run-ci.sh` builds pip-tui, runs `make check`, and runs the
demos with `ci/run-demos.sh`, which starts each in tmux, waits for
something it draws, sends the keys that end it and checks that it ends
cleanly. To run the same locally:

```sh
docker build -t pip-tui-ci ci
docker run --rm -v "$PWD":/src -w /src pip-tui-ci ci/run-ci.sh
```

While those two repositories are private, the repository secret
`DEPS_TOKEN` must hold a token that can read them (a fine-grained
token with read access to their contents). Locally, pass one with
`--secret id=deps_token,env=DEPS_TOKEN` to `docker build`.

`ci/run-demos.sh NAME...` runs only the demos named, outside Docker
too, after `make`.

## Demos

| Example | Shows |
| ------- | ----- |
| `wrist-computer-demo.scm` | A wrist-computer app: notebook pages of menus, labels, progress bars, buttons, dialogs, a text entry and a text area, a status line, a menubar, and a form for the resident's name; with a sound server, tabs clunk, buttons blip and click, and the radio plays chiptune stations with static between them |
| `tui-focus-demo.scm` | Two terminals and a menubar: Tab / Shift-Tab focus, resizing |
| `tui-label-demo.scm` | Labels and a progress bar |
| `tui-progress-bar-demo.scm` | Animated progress bars |
| `tui-list-menu-demo.scm` | Two list menus, one alphabetical, with disabled entries, scrolling, focus and mouse; add, remove, disable and enable entries |
| `tui-info-menu-demo.scm` | A description menu and an info menu, with word-wrapped entries of different heights |
| `tui-notebook-demo.scm` | A wrist-computer notebook: pages of widgets chosen with tabs at the bottom or top, boxed or not; hover, per-page focus |
| `gpsd-demo.scm` | Prints gpsd's latest fix, without a TUI; give a host and port to ask a gpsd elsewhere |
| `sqlite-menu-demo.scm` | A description menu that shows a database table and follows changes to it, including another program's (needs guile-sqlite3) |
| `tui-text-entry-demo.scm` | A one-line entry, a text area with Send and Cancel, and a form opened with a button; keys and mouse presses click when there is a sound server |
| `tui-dialog-demo.scm` | Buttons that open dialogs with two, one and no buttons; focus, hover, modal dialogs |
| `tui-menubar-demo.scm` | Menubar hotkeys (`x`, `y`, `z`, `f`, `b`) |
| `tui-typewriter-demo.scm` | Text typed a character at a time, wrapped at word boundaries before it is typed and scrolling at the bottom, with a disk drive grinding as it starts and a tick for each character when there is a sound server; a key shows the rest at once |
| `tui-terminal-demo.scm` | Text typed one character at a time, with a disk drive grinding as it starts and a tick for each character when there is a sound server, then links to choose with ↑ / ↓ / Enter; Enter or a click shows the rest at once |
| `tui-label-resize.scm` | Labels being resized |
| `highlight-test.scm` | Highlighting part of a label |
| `color-table.scm`, `color-names-table.scm` | The 256-colour palette and its names |
| `tui-image-demo.scm` | A picture in a tui-image and in an image viewer: drag, wheel, size buttons, and clicks that name a pixel and a grid square (needs libpng) |
| `audio-demo.scm` | Typing clicks from the chiptune generator (silent without the audio engine or a sound server) |

The progress bar, label-resize and gpsd demos end by themselves. The menubar,
terminal and audio demos end when you choose something, the text
entry demo with its Quit button, and the wrist-computer, focus, list menu,
info menu, notebook, dialog and database demos on `q`. The others end on a
keypress (the colour table on the second).

## Using the widgets

Widgets are created at a position and size (line, column, height,
width) with keyword properties. Interactive widgets get events from an
action map run by `main-loop`:

```scheme
(use-modules (ncurses curses)
             (pip-tui pip-tui))

(setlocale LC_ALL "")
(initscr)
(start-color!)
(cbreak!)
(noecho!)
(keypad! (stdscr) #t)
(curs-set 0)

(define label
  (tui-label-new 1 2 5 34
                 #:border-type 'border-light
                 #:horizontal-padding 1
                 #:text "Welcome back, resident."))

(define menubar
  (tui-menubar-new 7 2 3 34
                   #:border-type 'border-light
                   #:horizontal-alignment 'center
                   #:key-label-alist '((#\q . "QUIT"))))

(define amap (action-map-new '()))
(action-map-add-action! amap (widget-action-handler) menubar)

;; The menubar reports its keys as (menubar-keypress KEY LABEL WIDGET).
(define (quit-on-menubar-key target event state)
  (when (and (symbolic-event? event)
             (eq? 'menubar-keypress (car (event-get-data event))))
    (enqueue-symbolic-action 'main-loop-break #f))
  #f)
(action-map-add-action! amap (action-new "quit" #t #f quit-on-menubar-key #f) #f)

(main-loop amap)
(endwin)
```

To let the user Tab between several interactive widgets, register them
with `action-map-add-focusable!`. To follow terminal resizes, give
widgets a `#:layout` procedure; `examples/tui-focus-demo.scm` does
both.

`(pip-tui sqlite-menu)` fills a list, description or info menu from an
SQLite query of one column (labels) or two (keys and values), and
keeps it up to date:

```scheme
(use-modules (sqlite3) (pip-tui sqlite-menu))

(define db (sqlite-open "inventory.db"))
(tui-list-menu-attach-query! inventory db
                             "select name, weight from items where weight < ?"
                             10)
;; Check for changes, by this program or another, once a second.
(action-map-add-action! amap (tui-list-menu-refresh-action) inventory)
```

`tui-list-menu-populate!` and `tui-list-menu-sync!` run a query once,
the first replacing the entries and the second keeping the cursor on
the same row.

`(pip-tui gpsd)` asks gpsd for the latest fix. Each call connects,
asks and hangs up, within a timeout:

```scheme
(use-modules (pip-tui gpsd))

(gpsd-available?)          ; => "3.25", gpsd's version, or #f
(let ((fix (gpsd-fix)))    ; => gpsd's TPV report, or #f
  (and fix (>= (assq-ref fix 'mode) 2)
       (list (assq-ref fix 'lat) (assq-ref fix 'lon))))
```

A fix is an association list with gpsd's field names: `mode`, `time`,
`lat`, `lon`, `altHAE`, `altMSL`, `speed`, `track`, `climb` and error
estimates, as far as the receiver knows them.

## Status

### Framework
- [x] Events, actions and the main loop
- [x] Keyboard focus, with Tab / Shift-Tab
- [x] Shared widget base: border, padding, colours, show/hide,
      move/resize, layout on terminal resize

### Widget Containers
- [x] Notebook: pages of widgets chosen with tabs at the top or bottom

### Widgets
- [x] Label: (string) auto wrapping text in a box
- [x] Progress Bar: (string/number) a short text and a progress bar
- [x] Terminal: (string) auto wrapping text that reveals itself one
      character at a time. Bracketed text are clickable links.
- [x] Button: (string) pressed with Enter, Space or a click, highlighted on
      hover and focus.
- [x] Message Dialog (string x3): wrapped, centered text in a frame,
      with zero, one or two buttons.
- [x] Menu Bar: (alist key string) a small menu, arranged horizontally
      in one line, that associates keys with actions
- [x] List Menu: (list) a scrolling list of elements, where one can be
      selected.
- [x] Alphabetized List Menu: (list) a scrolling list of elements,
      where one can be selected.
- [x] Description Menu: (alist) a scrolling two-column list of keys
      and one-line values.
- [x] Info Menu: (alist) a scrolling two-column list of keys and long
      values, word-wrapped, so that entries may take several lines.
- [x] Image: a rendering of a PNG in sextant characters, alone or in
      a viewer with three sizes, panning, and clicks mapped back to the
      image's pixels
- [x] Form: (list) a form with fillable fields, on the ncurses form
      library, returning their values as an alist
- [x] Text Entry: (string) a one-line entry that submits on Enter
- [x] Text Area: (string) multi-line text editing with OK / Cancel

### Support Libraries
- [x] Streaming audio playback
- [x] Key clicks on user input
- [x] GPS position
- [x] Database query

### Applications
- [ ] Streaming music player
- [ ] Security camera control
- [ ] Retro-futurist blog engine

## Thought of the Day

Putting together a main loop with Pulseaudio support was more annoying
than I thought, but, it is cool that I get to recycle some chiptune code.

Guile's GStreamer support is rotten; how will I play Icecast streams?

If I really want to do fallback rendering for Latin1, it would take some effort.
