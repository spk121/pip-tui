# pip-tui completion plan

This plan brings pip-tui from its 2016 pre-alpha state to a usable
widget library. Plain TUI elements come first; multimedia comes last.
`TODO.org` keeps the original per-widget design notes.

## State as of 2016

**Working (on Guile 2.0 / guile-ncurses 1.7):**
- Framework: events (`event.scm`), actions and action maps, the main
  loop (`tui-action.scm`), clickable `[bracketed]` regions
  (`hotspot.scm`).
- Rendering helpers: `render-lib.scm` (backgrounds, borders, padding,
  wrapped text, bars, highlights), `string-lib.scm` (text width,
  wrapping, tabs), `border.scm` (six box styles), the green palette,
  right-to-left text via fribidi (`bidi.c`).
- Widgets with demos: Label, Progress Bar, Terminal, Menu Bar.
- Multimedia: PNG loader, image-to-block-art converter
  (`pip-image.scm`), PulseAudio tone and noise generator.

**Known problems:**
- Build lists were incomplete, and one `piptui.so` linked every C
  library, so the plain label demo needed libpulse and libpng.
- The umbrella module `pip-tui.scm` imported the deleted
  `(pip-tui menu)`.
- `list-menu.scm` was only started and does not compile.
- Every widget receives every event; there is no keyboard focus.
  Action return values meant to stop propagation are ignored. Resize
  events have no handler. The main loop sleeps in 1 ms steps.
- Label, Menu Bar, Progress Bar and Terminal each repeat ~150 lines of
  identical property and render boilerplate.
- No tests.

## Phase 0: Get it building again

- [x] Port the build to Guile 3.0.
- [x] Split the C code: core `piptui` (colours, bidi) and separate
      `piptui-png` and `piptui-pulseaudio` extensions, so the TUI
      builds without multimedia libraries.
- [x] Fix the Makefile source lists, make `load-extension` names
      consistent, add an `uninstalled-env` script.
- [x] Fix the umbrella module `(pip-tui pip-tui)`.
- [x] Add `srfi-64` unit tests for the screen-free modules
      (`string-lib`, `hotspot`, `data-lib`, `coords`, `action`,
      `action-map`) and wire them to `make check`. Fix the `coords`
      bugs.
- [x] Build against guile-ncurses 3.x and run the four existing demos,
      fixing whatever the port broke.

## Phase 1: Framework fixes that later widgets depend on

- [x] Keyboard focus and event routing: a focused widget, Tab /
      Shift-Tab to move focus, actions returning `#t` stop propagation.
- [x] Shared widget base: panel, border, padding, colours, alignment,
      show/hide, move, resize. Rebuild the four existing widgets on it.
- [x] Resize handling: deliver resize events so each widget re-lays
      itself out.
- [x] Main loop: wait on input with a timeout instead of the fixed
      1 ms sleep; keep idle events for animation.

### How the framework works now

- **Events** (`action-map-process-event`): keyboard, mouse and
  symbolic events stop at the first action that returns exactly `#t`;
  idle and resize events go to every action.
- **Focus** lives in the action map. Targets added with
  `action-map-add-focusable!` get keys only while focused; Tab and
  Shift-Tab move the focus unless the focused target consumes them;
  keys the focused target passes on go to non-focusable targets such as
  menubar hotkeys. Focus changes send `(focus-in . TARGET)` and
  `(focus-out . TARGET)`. A map with no focusable targets routes keys
  as before.
- **Main loop** waits in `getch` until input arrives or the next idle
  event is due. Idle events run 100 times a second, even under
  continuous input; the screen is repainted at most 60 times a second.
- **Widget base** (`(pip-tui tui-widget)`, GOOPS): `<tui-widget>` owns
  the panel and the common properties (border, padding, colours,
  attributes, alignment, `focus-border-color`, `layout`), draws
  background, border and padding, and calls the subclass's
  `widget-draw` for the contents. Subclasses can also define
  `widget-prepare!` (derived state such as wrapped text, redone on
  resize) and `widget-handle-event` (call `next-method` for events they
  don't handle). `widget-action-handler` is the one action every widget
  uses. Getters and setters for each property are made with
  `define-widget-property`; setters redraw at once.
- **Widgets**: `<tui-label>`; `<tui-menubar>`, a label whose text comes
  from its key-label alist; `<tui-progress-bar>`; `<tui-terminal>`.
  Their constructors take `y x height width` then keyword properties;
  the older exported names still work.
- **Layout**: a widget's `#:layout` procedure maps the screen's lines
  and columns to `(y x height width)`; it places the widget when it is
  made and on every resize.
- **Demo**: `examples/tui-focus-demo.scm` shows focus, Tab /
  Shift-Tab and resizing.

Widgets redraw on idle events only while they animate (the terminal
while it types); an idle screen uses about 1% of a CPU, down from 45%
before Phase 1.

## Phase 2: Plain TUI widgets, in dependency order

1. [ ] List Menu (finish `list-menu.scm` on the ncurses menu library):
       an unbordered scrolling list with ↑/↓ overflow markers, and a
       bordered fixed-height list with disabled items.
2. [ ] Alphabetized List Menu (List Menu with sorting on).
3. [ ] Description Menu: item and short description on one line.
4. [ ] Info Menu: list on the left, wrapped long description of the
       selected item on the right (reuses Label).
5. [ ] Button widget, then Message Dialog: wrapped, centred text in a
       frame with one or two buttons, highlighted on hover or focus.
6. [ ] Notebook (tabs): shows the panel group of the chosen tab and
       hides the rest.
7. [ ] Text Entry: multi-line editing with OK / Cancel.
8. [ ] Form: built from a simple Scheme description of the fields on
       the ncurses form library, returning the values as an alist.
9. [ ] Demo shell: one Pip-Boy-style app using Notebook, Menu Bar,
       lists, Label and Progress Bar.

## Phase 3: Support libraries that are not multimedia

- [ ] GPS position: gpsd JSON over TCP port 2947 in plain Scheme; a
      widget shows latitude and longitude.
- [ ] Database query: a thin wrapper (guile-sqlite3) plus a widget that
      shows results in an Info or Description Menu.

## Phase 4: Multimedia (last)

- [ ] Image widget: wrap `pip-image` and the PNG loader on the shared
      widget base; test dithering and palettes.
- [ ] Sound effects: make audio optional, verify under PipeWire's
      PulseAudio compatibility, wire up the sounds described in
      `TODO.org` (terminal clicks, drive-grind startup, button hover
      and click).
- [ ] Streaming audio: run an external player (`mpv` or `ogg123`) as a
      child process and control it, rather than reviving
      guile-gstreamer.

## Phase 5: Applications

- [ ] Retro-futurist blog engine (needs Form, Text Entry, database).
- [ ] Streaming music player (needs streaming audio).
- [ ] Security camera control (needs Image).

## Status of Phase 0

Phase 0 is complete. Building and testing:

```sh
make            # core + TUI modules (TUI needs guile-ncurses 3.x)
make core       # only the modules that do not need guile-ncurses
make media      # PNG and PulseAudio extensions and modules
make image      # image renderer (needs tui and media)
make check      # unit tests (need only `make core`)
./uninstalled-env guile examples/tui-label-demo.scm
```

Verified under Guile 3.0.9 and guile-ncurses 3.1 (built from source
against ncursesw 6.4) on Ubuntu 24.04:
- `make`, `make media`, `make image` and `make check` build cleanly
  (5 test files, all passing). The only compiler warnings left are the
  expected "possibly unbound" ones for procedures defined by C
  extensions, and unused variables in `pulseaudio.c`.
- The four widget demos (`tui-label-demo`, `tui-progress-bar-demo`,
  `tui-menubar-demo`, `tui-terminal-demo`) run in an 80×24
  xterm-256color terminal, draw correctly, respond to keys and exit
  cleanly. So do `tui-label-resize`, `color-table`,
  `color-names-table`, `highlight-test`, `png-dither-demo` and
  `pulseaudio-demo`.

Bugs fixed during the Phase 0 port:
- `coords-zero-area?` used `and` instead of `or`;
  `string-trim-right-to-width` counted codepoints instead of cells;
  `data-lib` used `uniform-vector?`, removed in Guile 3; `bidi.c`
  leaked three buffers per call; `pulseaudio.c` did not compile and
  wrote debug files every 100 tones.
- `uninstalled-env` was listed in `.gitignore` (copied from
  guile-ncurses), so it had never been committed.
- `tui-terminal-demo` passed the action constructors
  `tui-terminal-action-handler` and `pulseaudio-idle-handler` instead
  of calling them.
- `audio-iterate` did a blocking PulseAudio iteration, so with no
  sound server running the main loop froze before drawing anything.
  It is now non-blocking and skips a failed context.
- `pulseaudio.scm` used `idle-event?` without importing
  `(pip-tui event)`.
- `tui-menubar`: a one-entry menubar referenced an unbound
  `entry-string`; the unexported text getter and setter called
  accessors that do not exist, and are now
  `tui-menubar-get-key-label-alist` and
  `tui-menubar-set-key-label-alist!`.
- `read-png` did not check `fopen` and called `abort()` on any libpng
  error, so a missing file segfaulted; it now raises a Scheme error and
  frees its buffers. `png-dither-demo` named a nonexistent
  `images/gaucho.png`.
- `color-table` looped over every colour pair (65536 under ncurses 6),
  past the 256 colours and past guile-ncurses' `short` limit.
- `pulseaudio-demo` used an action API that predated the current one;
  rewritten on `action-map-add-action!`.

Notes for building guile-ncurses 3.1 from git:
- `configure.ac` asks for Autoconf 2.73; Ubuntu 24.04 has 2.71, which
  works if `AC_PREREQ` is lowered.
- Do not pass `--with-ncursesw`: `AC_ARG_WITH` sets
  `with_ncursesw=no` whenever the option is given at all, so it builds
  against narrow `libncurses` and every box-drawing and block character
  prints as `M-b~V~H`. Leave the option out and configure finds
  ncursesw by itself.
- The demos need a UTF-8 locale (e.g. `LC_ALL=C.UTF-8`).

## Decided: guile-ncurses, not SDL

An SDL backend was considered, because the Pip-Boy of the games is
really a raster display with scanlines, glow and pixel images rather
than a text terminal. It was rejected at the start of Phase 1: running
in an ordinary terminal (and over SSH) is the point of the project, and
a terminal gets close enough with box-drawing characters, quadrant or
Braille block art, and 256-colour greens.

So widgets are written directly on guile-ncurses, with no backend
abstraction layer. List Menu and Form use the ncurses menu and form
libraries, drawing extras such as the ↑/↓ overflow markers themselves.
