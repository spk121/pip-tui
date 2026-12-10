# pip-tui completion plan

This plan brings pip-tui from its 2016 pre-alpha state to a usable
widget library. Plain TUI elements come first; multimedia comes last.
Applications built on it, such as a blog engine or a music player,
belong in repositories of their own that use pip-tui as a library.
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
9. [x] Demo shell (`examples/wrist-computer-demo.scm`): one
       wrist-computer app using Notebook, Menu Bar, lists, Label and
       Progress Bar, and the Dialog, Text Entry and Form as well.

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
  has a demo in `examples/`, and `wrist-computer-demo.scm` uses them all.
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

- [x] Images: `(pip-tui image)` and `(pip-tui tui-image)`, which
      replace `pip-image` and the PNG loader.
  - [x] A new image module, `(pip-tui image)`, starting over from
        `pip_png.c` and `pip-image.scm`: PNGs load as 8-bit RGB
        through libpng's simplified API, shrink by averaging in linear
        light, and render in sextant characters (2 x 3 pixels a cell),
        each cell's pair of colours and pattern chosen by a search of
        every pair of the palette's colours, by default xterm's 256.
        `image-renderings` makes three sizes, fitted to 320 x 240,
        160 x 120 and 80 x 60 pixels, the height reduced more than the
        width for the shape of a sextant pixel.  `tests/test-image.scm` checks
        it, the search against a search of every pair and pattern.
  - [x] Draw a rendering in a widget: `(pip-tui tui-image)` has
        `tui-image`, one rendering in an optional frame, and
        `tui-image-viewer`, a frame with size buttons, panning by drag
        and arrows, the wheel for the size, and `image-click` with the
        pixel of the original image.  `tests/test-tui-image.scm` and
        `examples/tui-image-demo.scm`.
  - [x] Take the old `png.scm`, `pip-image.scm`, `pip_png.c` and
        `png-dither-demo.scm` away, with `make media` and `make image`.
- [x] Typed text: `(pip-tui tui-typewriter)` types its text a
      character at a time on idle events, wrapped at word boundaries
      before it is typed and scrolling at the bottom, and runs
      `typewriter-hook` for the graphic characters it types;
      `typeclick-attach!` in `(pip-tui audio)` hangs a tick on it.
      `tests/test-tui-typewriter.scm` and
      `examples/tui-typewriter-demo.scm`.
  - [x] `tui-terminal` is a `tui-typewriter` with links: it types,
        wraps, scrolls and ticks the same way, and scrolls to the
        selected link.
- [x] Audio engine: replace the single chiptune stream with the design
      in "Audio design" below.  The demos use it, and the old
      `(pip-tui pulseaudio)` is gone.
  - [x] Make audio optional at build time and at run time: with no
        libpulse or no sound server, programs run silently.  `make`
        builds the extension only if libpulse is installed, and
        `(pip-tui pulseaudio)` falls back to silent stand-ins.
  - [x] Engine core without PulseAudio: ring buffers, mixers, fades,
        file sources, and tests that drive it by hand.  The C core is
        `audio-engine.c`, its Guile bindings `audio-guile.c`, and the
        module `(pip-tui audio)`; `tests/test-audio-engine.scm` checks
        it frame by frame.  It already has the effects and loops, the
        next-source slot, events and ducking of the later steps; what
        is left of those is wiring them to PulseAudio, and stations.
  - [x] PulseAudio layer: the threaded main loop and the four streams,
        replacing `audio-iterate` and the Scheme write callback.  This
        is `audio-pulse.c`, with a feeder thread that decodes ahead;
        `audio-open` starts it, and `tests/test-audio-server.scm`
        checks it when a sound server is running.
  - [x] Effects and loops: samples in memory, effects at once or at a
        time, two loop slots.  Done with the two steps above, and
        checked by ear: recorded from a null sink, every sound is at
        its frequency and time.
  - [x] Music and voice: file sources, the next-source slot, ducking;
        `(pip-tui radio)` with stations that resume or play live.
        `tests/test-radio.scm` checks a live station tuned in after
        many times round its playlist, and after its events were not
        taken for longer than a song.
  - [x] Chiptune source: the current generator with 8 voices, notes on
        the source's timeline, and the commit point.  The generator is
        `audio-chiptune.c`; a tune plays through `chiptune-source` as
        music or voice, or renders to a sample.  Songs are files of
        chiptune actions, read by `(pip-tui chiptune)`, and a station
        can play them like sound files.  `tests/test-chiptune.scm`
        checks it.  The Scheme sequencer that commits bar by bar, for
        music made as it plays, is not written yet; `tune-note!` and
        `tune-commit!` are what it needs.
  - [x] Command source, for online streams through ffmpeg:
        `command-source` and `stream-source`, and URLs as songs of a
        resume station.  `tests/test-command-source.scm` checks it,
        with `cat` for the commands and ffmpeg where it is installed.
  - [x] Verify under PipeWire's PulseAudio server as well as under
        PulseAudio.  Under PipeWire 1.0.5 with WirePlumber, the tests
        pass, and a recording of effects, music, a chiptune song and an
        http stream has every sound at its frequency and time.  A
        server that took the connection but never set up a stream made
        `audio-open` wait for ever; it now gives up after 5 seconds.
- [x] Sound effects: wire up the sounds described in `TODO.org`.
  - [x] Key clicks on user input: `input-hook` in `(pip-tui
        tui-action)` runs for each key and mouse button press that the
        main loop or `tui-form-run` reads, and `keyclick-attach!` /
        `keyclick-detach!` in `(pip-tui audio)` hang a click on it.
        `tests/test-tui-keyclick.scm` checks it.
  - [x] Tab clicks: `notebook-change-hook` in `(pip-tui tui-notebook)`
        runs on each change of page, and `tabclick-attach!` /
        `tabclick-detach!` hang a sound on it.
  - [x] Type clicks: `typewriter-hook` in `(pip-tui tui-typewriter)`
        runs as a typewriter or terminal types, and
        `typeclick-attach!` / `typeclick-detach!` hang a tick on it.
  - [x] The drive: `typewriter-start-hook` runs as a typewriter or
        terminal starts to type, and `drivegrind-attach!` hangs the
        sound of a disk drive seeking on it.
  - [x] Buttons: `button-hover-hook` and `button-press-hook` in
        `(pip-tui tui-button)` run as the pointer comes over a button
        and as it is pressed, and `buttonhover-attach!` and
        `buttonclick-attach!` hang a blip and a click on them.
- [x] Radio: `(pip-tui radio)` plays stations of sound files,
      chiptunes and online streams (through ffmpeg) as the music.
  - [x] Static between stations: `radio-set-static!` and
        `radio-tune!`'s `#:static`, with `static-tune` built in.
        `tests/test-radio.scm` checks it.

## Audio design

### The worst case

The design starts from everything playing at once:

1. **Music**: one of
   - a radio station's songs, played in turn from a list;
   - an online stream, such as an Icecast station;
   - chiptune music, whose notes on 8 voices are enqueued from Scheme
     and rendered seconds ahead of playback.

   Stations can be changed, so music starts and stops, skips songs, and
   remembers where each station was.
2. **Voice**: a long one-shot sound, such as a voice message, which can
   be stopped early.
3. **Loops**: up to two short sounds repeating, such as an alarm and
   rain.
4. **Effects**: short sounds that must land on time: key clicks, button
   presses, the hard drive seeking and grinding.

All four play together, while the main loop redraws the screen and
reads the keyboard.

### Streams

There is one PulseAudio playback stream for each of the four roles, and
the sound server mixes them.

| Stream  | Plays                              | Target latency | `media.role` |
|---------|------------------------------------|----------------|--------------|
| music   | one source at a time, gaplessly    | about 500 ms   | `music`      |
| voice   | one sound file                     | about 500 ms   | `game`       |
| ambient | two loop slots, mixed              | about 200 ms   | `game`       |
| effects | up to 8 samples at once, mixed     | about 25 ms    | `event`      |

Separate streams let each have its own latency: only effects pay for a
short one.  Stopping or changing one never disturbs another, and the
user can set each one's volume in the desktop's mixer.  The voice
stream is not given the role `phone`, which some servers use to
silence music on their own; pip-tui ducks the music itself.

Every stream is 48 kHz, stereo, 32-bit float.  Sources at another rate
are resampled, with libsamplerate, before they reach a stream, and mono
sources are copied to both channels.  So a playlist that mixes 44.1 kHz
and 48 kHz files plays without reopening the stream.

### Threads

Scheme never runs on an audio thread, and the audio never waits for
Scheme.  A 25 ms buffer underruns if anything holds it up for 25 ms,
and an ncurses redraw or a garbage collection can take that long.  So
the current design, iterating the PulseAudio main loop from the idle
handler and calling a Scheme procedure for samples, is replaced:

- **The PulseAudio thread** (`pa_threaded_mainloop`) runs the four
  write callbacks.  They do no I/O and take no locks that Scheme
  holds: music and voice copy from ring buffers, and ambient and effects
  mix samples that are already in memory.
- **The feeder thread** fills the music and voice ring buffers: it
  decodes files, reads the pipe of a stream's decoder process, and
  renders chiptune notes.  It may block on the disk or the network
  without harming playback, which is seconds ahead.
- **The Guile thread** sends commands to the engine through a queue
  under a mutex, and reads the engine's events from another.  The audio
  idle handler turns those events into symbolic events, as the widgets'
  events are, such as `(audio-music-ended ID finished)`.

### Sources

The music and voice streams play sources, which the feeder thread reads:

- **file**: a sound file, decoded by libsndfile: WAV, FLAC, Ogg Vorbis
  and Opus, and MP3 from libsndfile 1.1.0.  It can start at any frame,
  so a station can resume in the middle of a song.
- **command**: raw samples read from the standard output of a child
  process.  This is how online streams play: something like `ffmpeg
  -i URL -f f32le -ar 48000 -ac 2 -` deals with HTTP, TLS, codecs and
  reconnecting, which pip-tui need not.  A child process is the
  choice for now; decoding streams inside pip-tui may come later.

  The feeder reads the pipe without blocking, so a stalled stream does
  not hold up the voice.  A command starts when it first writes, so a
  stream that cannot connect is reported as failed rather than as
  started and finished.  A cut kills the command, and so does
  `audio-close`.  A stream has no length, so a live station cannot
  place one, and a resume station plays it from wherever it is now;
  when it ends or drops, the station goes on to its next song, which
  for a station of one stream reconnects to it.
- **chiptune**: the tone and noise generator, below.

The music stream has a slot for the next source as well as the current
one.  When the current source ends, the next starts with no gap, and
the engine reports both events, so that Scheme can fill the slot again.

### Chiptune

The generator's tones and noises, with their envelopes, become a
source with 8 voices.

Notes are timed in seconds on the source's own timeline, where 0 is
when it started, not by the wall clock, so a slow main loop cannot make
them late.

The feeder renders about 2 seconds ahead of playback.  It never renders
past the **commit point**, the time up to which Scheme has promised
that every note is enqueued.  So a note is never missed because it came
after the renderer had passed its time.

A sequencer in Scheme runs on a repeating timer from the idle handler,
every 250 ms or so:

1. Ask for the source's position.
2. While the commit point is less than 3 seconds ahead of it, enqueue
   the notes of the next bar and move the commit point to the bar's end.

If Scheme stalls for longer than the lookahead, the music pauses at the
commit point rather than playing wrong notes.  It goes on when the
sequencer catches up.

Each voice plays one note at a time: a note cuts off the one before on
its voice.  Noise is made by a generator seeded from each note, so a
tune sounds the same from wherever it starts.

**Songs.** A chiptune song is a file of actions, read as data and never
run:

```scheme
(chiptune-song
  (title "Vault march")
  (length 2)                       ; optional: may end with a rest
  (note 0 0 #:pitch c4 #:sustain 0.3)
  (note 1 0.5 #:pitch e4 #:wave sine)
  (repeat 4 0.5                    ; 4 times, each 0.5 s later
    (note 7 0 #:freq 800 #:noise #t #:sustain 0)))
```

All of a song's notes are known once it is read, so it has a length
and can start anywhere in it.  A station's songs may be sound files,
song files or tunes, mixed, and it resumes, wraps round and plays live
with them all alike.

### Stations and playlists

Stations live in Scheme, in a new `(pip-tui radio)`; the engine only
plays sources and reports positions.

A station has a name, its songs (sound files, chiptune song files or
tunes, and later stream URLs), and its place: which song, and how far into it.  Each station is
made in one of two modes, chosen by the program:

- **resume** picks up where the station was left.
- **live** behaves as if the station had kept playing while the radio
  was tuned elsewhere.  Its place is the time since a start time,
  modulo the playlist's length, which needs each song's duration from
  libsndfile.  The time away may be any number of times round the
  playlist, so the place is worked out in exact arithmetic, never by
  stepping through songs.  By default the start time is 0 by the time
  of day, so a live station is at the same place in every run.
  Skipping a song moves the station's timeline on.

Tuning to a station asks the engine for the current station's place
and saves it, then starts the new station at its own place, with a
short fade.  Skipping starts the next song now.  A stream station
reconnects when it is tuned again.

The radio queues each song as the one before starts, so it depends on
the engine's events being taken, which `audio-event-hook` lets it see
whoever takes them.  If they are not taken for longer than a song, the
music stops; when they are, a resume station plays its next song, and
a live station starts again where its clock says, which may be many
times round the playlist.

### Voice

Only one voice sound plays at a time, and a new one replaces it.  By
default it lowers the music to 30% while it plays, with a short ramp
down and back; `#:duck 1.0` leaves the music alone.  It ends with `(audio-voice-ended ID finished)`, or
`(audio-voice-ended ID stopped)` when stopped early.

### Loops and effects

**Samples.** Samples are loaded into memory before use, either from a
file or rendered from chiptune notes.  Rendering lets the generator
synthesize clicks and drive noises, so there is less to record and
license.

**Loops.** Each loop slot repeats a sample seamlessly until it is
stopped, with a fade in and out and a volume of its own.

**Effects.** An effect plays at once or at a time on the effects
stream's clock:
- at once, it is heard within about 25 ms;
- at a time that is further ahead than the latency, it starts on that
  exact sample.

A drive noise can therefore be scheduled as a sequence, such as a seek,
another seek 80 ms later, then a grind.  Up to 8 effects sound at once;
a ninth stops the oldest.

### Clicks and fades

Starting, stopping, skipping and changing volume all ramp over 5 to 10
ms, so that nothing clicks.

### API sketch

```scheme
;; (pip-tui audio)
(audio-open)  (audio-close)  (audio-state)  (audio-idle-handler)

;; Sources
(file-source PATH #:start SECONDS)
(command-source PROGRAM ARG ...)     ; raw f32le, 48 kHz, stereo
(stream-source URL)                  ; through ffmpeg
(chiptune-source TUNE #:start SECONDS)

;; Music: one source at a time, and one queued
(music-play! SOURCE #:fade SECONDS)  => ID
(music-queue! SOURCE)                => ID
(music-skip!)  (music-stop! #:fade SECONDS)
(music-position)                     => (ID . SECONDS) or #f
(music-volume! LEVEL)

;; Chiptune
(make-tune)
(tune-note! TUNE VOICE TIME #:pitch #:freq #:attack ... #:wave #:noise)
(tune-commit! TUNE TIME)  (tune-commit-point TUNE)
(tune-end! TUNE [TIME])   (tune-length TUNE)
(load-chiptune-song PATH)            => TUNE   ; (pip-tui chiptune)

;; Voice
(voice-play! PATH #:duck LEVEL)      => ID   ; LEVEL defaults to 0.3
(voice-stop! #:fade SECONDS)

;; Samples, loops and effects
(sample-load! NAME PATH)
(sample-render! NAME TUNE)           ; from chiptune notes
(loop-start! SLOT NAME #:fade SECONDS #:volume LEVEL)
(loop-stop! SLOT #:fade SECONDS)
(effect-play! NAME #:at TIME #:volume LEVEL #:pan PAN)
(effect-time)                        ; the effects stream's clock

;; (pip-tui radio)
(make-station NAME SONGS #:mode MODE) ; 'resume or 'live
(radio-tune! STATION)  (radio-skip!)  (radio-off!)
(station-place STATION)              => (INDEX . SECONDS)
```

Events, as symbolic events from the audio idle handler:
- `(audio-music-started ID)` and `(audio-music-ended ID REASON)`, where
  REASON is `finished`, `stopped`, `skipped` or `failed`;
- `(audio-voice-ended ID REASON)`;
- `(audio-error STREAM MESSAGE)`.

Without libpulse or a sound server, every procedure is still there and
does nothing, as now.

### Testing

The engine's core, meaning the ring buffers, mixers, sources, chiptune
renderer and scheduling, is C that does not call PulseAudio.  Tests
drive it by hand, asking for N frames as a stream would, and check:
- that an effect scheduled at a time starts on the right sample;
- that a source plays on gaplessly into the next;
- that the renderer stops at the commit point;
- that fades have no step.

Only a thin layer talks to PulseAudio, and that is checked by ear and
under both PulseAudio and PipeWire, and by a test that runs when a
sound server is there: the effects clock runs, a song plays to its end
with its events, and the music stream does not run dry.

### Dependencies

- libpulse, as now.
- libsndfile and libsamplerate, both new; they are widely packaged.
  Without them the audio extension is not built, and programs run
  silently, as they do without libpulse.
- At run time, ffmpeg (or another decoder that writes raw samples) for
  online streams only.

The old API, `tone`, `noise`, `Beep` and `pulseaudio-set-write-cb!`
with its numbered channels, is replaced, and its module
`(pip-tui pulseaudio)` removed; `pulseaudio-demo` became `audio-demo`.

## Status of Phase 0

Phase 0 is complete. Building and testing:

```sh
make            # core + TUI modules (TUI needs guile-ncurses 3.2)
make core       # only the modules that do not need guile-ncurses
make media      # PNG extension and modules, plus audio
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

An SDL backend was considered, because the wrist computer of the games
is really a raster display with scanlines, glow and pixel images rather
than a text terminal. It was rejected at the start of Phase 1: running
in an ordinary terminal (and over SSH) is the point of the project, and
a terminal gets close enough with box-drawing characters, quadrant or
Braille block art, and 256-colour greens.

So widgets are written directly on guile-ncurses, with no backend
abstraction layer. The Form uses the ncurses form library; the List
Menu draws itself, since the ncurses menu library can neither scroll
sideways nor draw the ↑/↓ overflow markers.
