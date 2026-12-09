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

1. [x] List Menu (`tui-list-menu.scm`): one-line entries, given as
       strings or as lists of a string and keywords (`#:disabled`,
       `#:data`); disabled entries; scrolling up and down with ↑/↓
       markers, and sideways for wide entries; optional border; API
       to add, remove, enable and disable entries; keyboard focus and
       mouse.  Drawn directly rather than with the ncurses menu
       library, which cannot scroll sideways or draw the markers.
2. [x] Alphabetized List Menu: the List Menu's `#:alphabetical?`
       option, with `tui-alphabetical-list-menu-new` as a shorthand.
       `#:collation` picks the current locale's order, a named
       locale's, or Unicode code point order.
3. [x] Description Menu: a List Menu with two columns, keys and
       one-line values (`tui-description-menu-new`).
4. [x] Info Menu: a Description Menu that word-wraps long values, so
       entries may take several lines (`tui-info-menu-new`, or
       `#:wrap? #t`).
5. [x] Button widget (`tui-button.scm`), then Message Dialog
       (`tui-dialog.scm`): wrapped, centred paragraphs in an optional
       frame with zero, one or two buttons, highlighted on hover or
       focus; with no buttons, an [x] at the top right closes it.
       `tui-dialog-open!` makes a dialog modal.
6. [x] Notebook (`tui-notebook.scm`): pages of widgets chosen with
       labels on a line at the bottom or top of the screen, the current
       one boxed or in bold; shows the widgets of the chosen page and
       hides the rest, and keeps the keyboard focus of each page.
7. [x] Text Entry: one-line (`tui-entry.scm`), submitting on Enter,
       and multi-line (`tui-text-area.scm`) with OK / Cancel.
8. [x] Form (`tui-form.scm`): built from a simple Scheme description
       of the fields on the ncurses form library, returning the values
       as an alist.
9. [x] Demo shell (`examples/pip-boy-demo.scm`): one Pip-Boy-style
       app using Notebook, Menu Bar, lists, Label and Progress Bar,
       and the Dialog, Text Entry and Form as well.

### Status of Phase 2

Phase 2 is complete; it ends at version 0.1.1.

- Every widget is a `<tui-widget>` subclass with a `tui-...-new`
  constructor taking `y x height width` and keyword properties, and
  reports what the user does as a symbolic event, such as
  `(list-menu-select INDEX LABEL MENU)` or `(button-press LABEL
  BUTTON)`; each module's header lists its keys and events.
- The Form is the exception: `tui-form-run` sets the main loop aside,
  reads the keyboard itself until the form is submitted or cancelled,
  and returns the values.  Forms are expected to be rare.
- Dialogs are made modal with `tui-dialog-open!`, and a notebook keeps
  the keyboard focus of each page with `tui-notebook-attach!`.
- Each widget has screen tests (`tests/screen.scm` runs ncurses on a
  screen made with `newterm`); `make check` runs 19 test files.  Each
  has a demo in `examples/`, and `pip-boy-demo.scm` uses them all.
- The work turned up bugs in guile-ncurses, fixed in 3.2, which
  pip-tui now needs: `ungetch` turned key codes into characters,
  `set-field-type!` refused `TYPE_INTEGER`, and a field freed after
  its screen was deleted crashed.
- Not done, and left to Phase 4: the sounds of buttons, dialogs and
  the terminal.

## Phase 3: Support libraries that are not multimedia

- [x] GPS position: gpsd JSON over TCP port 2947 in plain Scheme.
      No widget: `(pip-tui gpsd)` has `gpsd-available?` and
      `gpsd-fix`, which returns gpsd's latest time, position and
      velocity report; `examples/gpsd-demo.scm`.
- [x] Database query: a thin wrapper (guile-sqlite3) plus a widget that
      shows results in an Info or Description Menu.  `(pip-tui
      sqlite-menu)` fills any list menu from a query of one or two
      columns and syncs it when the database changes;
      `examples/sqlite-menu-demo.scm`.  Needs the fixed guile-sqlite3.

### Status of Phase 3

Phase 3 is complete; it ends at version 0.1.2.

- `(pip-tui gpsd)` is a core module in plain Scheme, with a small JSON
  reader of its own: guile-json would add a dependency for no gain on
  gpsd's one-object lines.  Each call connects, asks and closes, so a
  program can call it from an idle handler.  It was tried against
  gpsd 3.25 fed by gpsfake, both with gpsd already reading the
  receiver (`-n`) and waking it.  Turning a position into a place
  name, as TODO.org hoped, is not done.
- `(pip-tui sqlite-menu)` is built only when guile-sqlite3 is
  installed, as audio is built only with libpulse.  It is not a new
  widget: it fills the existing list, description and info menus, and
  `tui-list-menu-update-entries!` was added to the list menu so that
  a sync keeps the cursor and scrolling.  Changes are noticed through
  SQLite's `data_version` and `total_changes()`, which cost two small
  queries a check.
- guile-sqlite3 is largely unmaintained.  The work found and fixed a
  dozen bugs in it, in github.com/spk121/guile-sqlite3, to be sent
  upstream; pip-tui needs that version.  Among them: a trace callback
  could be garbage collected while in use, SQL ending in whitespace or
  a comment over-read, `sqlite-exec` did not pass UTF-8, and binding
  ignored errors.
- Neither module is re-exported by `(pip-tui pip-tui)`; import them
  by name.  `make check` runs 21 test files.

## Phase 4: Multimedia (last)

- [ ] Image widget: wrap `pip-image` and the PNG loader on the shared
      widget base; test dithering and palettes.
- [ ] Audio engine: replace the single chiptune stream with the design
      in "Audio design" below.
  - [x] Make audio optional at build time and at run time: with no
        libpulse or no sound server, programs run silently.  `make`
        builds the extension only if libpulse is installed, and
        `(pip-tui pulseaudio)` falls back to silent stand-ins.
  - [ ] Effects loop: a low-latency stream that plays short samples
        loaded into memory, mixing ones that overlap.
  - [ ] Music loop: a high-latency stream fed by a source that is
        either a sound file decoded by libsndfile or the chiptune
        generator.
  - [ ] Verify under PipeWire's PulseAudio server as well as under
        PulseAudio.
- [ ] Sound effects: wire up the sounds described in `TODO.org`
      (terminal key clicks, the drive-grind startup, button hover and
      click, Pip-Boy clicks).
- [ ] Radio: play a list of sound files as an in-game radio station,
      then stream online stations (see the open question below).

## Audio design

The Pip-Boy needs short clicks that follow the user's input, and
longer audio such as songs on its radio.  In-game terminals need key
clicks and fake hard-drive noise.  pip-tui gets both from two
PulseAudio playback streams, which the sound server mixes.

Why PulseAudio: the PulseAudio client library, libpulse, is the one
audio API that works on both kinds of Linux desktop in use today.  Most
distributions now run PipeWire, which includes a PulseAudio server
(`pipewire-pulse`), so a libpulse program runs there unchanged.
GStreamer and FFmpeg decode media files and pass the sound on to the
sound server themselves; they are not another way to reach the
speakers.  Writing to ALSA directly fights the sound server for the
device.

The current code (`pulseaudio.c`, `pulseaudio.scm`) has one stream, at
44.1 kHz with a five-second buffer, fed by a chiptune generator: tones
and noise with attack, decay, sustain and release envelopes, enqueued
on numbered channels.  That generator is kept and becomes one of the
music loop's sources.

### Effects loop: low latency

- Short sounds: key clicks, mouse clicks, hard-drive seeks and grinds,
  Pip-Boy dial clicks.
- The samples are loaded into memory as raw PCM when the program
  starts (with libsndfile, from WAV or FLAC files), so playing one
  never touches the disk or a decoder.
- A target buffer of about 20 to 30 ms (`pa_buffer_attr.tlength`), so a
  click lands with the keypress.
- A request from Scheme, such as `(play-effect 'key-click)`, adds the
  sample to a list of active sounds.  The write callback sums the
  active sounds, clips the result to 16 bits, and drops each sound when
  it ends.  Long sounds like a drive grind can loop until stopped.

### Music loop: high latency

- Long sounds: songs, radio stations, chiptune music.
- A target buffer of a few hundred milliseconds, so a slow screen
  redraw or a busy main loop does not make the sound skip.
- The stream plays one source at a time; changing the source cuts or
  fades from one to the next.  Sources:
  - a sound file, decoded by libsndfile as the stream asks for data
    (`sf_readf_short`).  libsndfile reads WAV, FLAC, Ogg Vorbis and
    Opus, and MP3 from version 1.1.0;
  - the chiptune generator, the current tone and noise code;
  - a playlist: a list of files played in turn, which is enough for an
    in-game radio station of local songs.

### Main loop

Both streams use the non-blocking PulseAudio main loop that the idle
handler already iterates (`audio-iterate`), so audio adds no threads.
The effects loop has the tightest deadline, so the main loop's idle
rate (100 per second) must stay high enough to refill a 20 to 30 ms
buffer.  If it cannot, the fallback is `pa_threaded_mainloop` for the
audio alone.

### Open questions

- Online radio: libsndfile can decode from a callback
  (`sf_open_virtual`) rather than a file, so an Icecast Ogg stream
  might be read over HTTP and fed to it.  The alternative is the
  earlier plan of running `mpv` or `ogg123` as a child process.
- Sample files: the clicks and drive noises have to be recorded or
  synthesized, and their licence must allow them in the distribution.
  The chiptune generator might synthesize some of them.

## Phase 5: Applications

- [ ] Retro-futurist blog engine (needs Form, Text Entry, database).
- [ ] Radio and music player (needs the music loop).
- [ ] Security camera control (needs Image).

## Status of Phase 0

Phase 0 is complete. Building and testing:

```sh
make            # core + TUI modules (TUI needs guile-ncurses 3.2)
make core       # only the modules that do not need guile-ncurses
make media      # PNG and PulseAudio extensions and modules
make image      # image renderer (needs tui and media)
make check      # unit tests; `make check-core` needs only `make core`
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

Notes for building guile-ncurses 3.1 from git, both fixed in 3.2:
- `configure.ac` asked for Autoconf 2.73; Ubuntu 24.04 has 2.71, which
  works if `AC_PREREQ` is lowered.
- `--with-ncursesw` set `with_ncursesw=no` whenever the option was
  given at all, so it built against narrow `libncurses` and every
  box-drawing and block character printed as `M-b~V~H`.

The demos need a UTF-8 locale (e.g. `LC_ALL=C.UTF-8`).

## Decided: guile-ncurses, not SDL

An SDL backend was considered, because the Pip-Boy of the games is
really a raster display with scanlines, glow and pixel images rather
than a text terminal. It was rejected at the start of Phase 1: running
in an ordinary terminal (and over SSH) is the point of the project, and
a terminal gets close enough with box-drawing characters, quadrant or
Braille block art, and 256-colour greens.

So widgets are written directly on guile-ncurses, with no backend
abstraction layer. The Form uses the ncurses form library; the List
Menu draws itself, since the ncurses menu library can neither scroll
sideways nor draw the ↑/↓ overflow markers.
