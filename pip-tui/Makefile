SHELL=/bin/sh

# The Package identifiers
export PACKAGE = pip-tui
export PACKAGE_BUGREPORT = mike@lonelycactus.com
export PACKAGE_NAME = pip-tui
export PACKAGE_STRING = pip-tui 0.1.2
export PACKAGE_TARNAME = pip-tui
export PACKAGE_URL = https://github.com/spk121/pip-tui
export PACKAGE_VERSION = 0.1.2

################################################################
# EXECUTABLES

MKDIR = mkdir
GUILE_EFFECTIVE_VERSION ?= 3.0
GUILE ?= guile
GUILD ?= guild
INSTALL = /usr/bin/install --verbose --compare
INSTALL_DATA = ${INSTALL} --mode=644
PKG_CONFIG ?= pkg-config

################################################################
# STANDARD INSTALL DIRECTORY VARIABLES

prefix ?= /usr/local

################################################################
# NON-STANDARD INSTALL DIRECTORY VARIABLES

# Installed .scm scheme libraries go here
guilesitedir :=\
 $(shell $(PKG_CONFIG) guile-$(GUILE_EFFECTIVE_VERSION) --variable=sitedir)
pkgguilesitedir = ${guilesitedir}/${PACKAGE}

# Compiled C extension libraries go here
guileextensiondir :=\
 $(shell $(PKG_CONFIG) guile-$(GUILE_EFFECTIVE_VERSION) --variable=extensiondir)

# Compiled .go scheme libraries go here
guileobjectdir := $(shell $(GUILE) -c "(display (%site-ccache-dir))")
pkgguileobjectdir = $(guileobjectdir)/${PACKAGE}

srcdir = .

################################################################
# FLAGS

GUILE_CFLAGS := $(shell $(PKG_CONFIG) guile-$(GUILE_EFFECTIVE_VERSION) --cflags)
GUILE_LIBS := $(shell $(PKG_CONFIG) guile-$(GUILE_EFFECTIVE_VERSION) --libs)

CPPFLAGS += -I$(srcdir)
CFLAGS ?= -g -O2
CFLAGS += -fPIC -Wall $(GUILE_CFLAGS)
LDFLAGS += -shared -fPIC

# SCM compiler
SCMFLAGS := -Wformat -Wunbound-variable -Warity-mismatch

# Environment used to compile and test Scheme modules from the build tree.
# GUILE_EXTENSIONS_PATH lets load-extension find the freshly built
# libguile-piptui shared library.
SCM_ENV = LC_ALL=C.UTF-8 GUILE_AUTO_COMPILE=0 \
 GUILE_LOAD_PATH="$(abspath ..):$(GUILE_LOAD_PATH)" \
 GUILE_LOAD_COMPILED_PATH="$(abspath ..):$(GUILE_LOAD_COMPILED_PATH)" \
 GUILE_EXTENSIONS_PATH="$(abspath .):$(GUILE_EXTENSIONS_PATH)"

################################################################
# C EXTENSIONS

# Core extension: colour distance and bidi.  Needs fribidi.
CORE_LIB = libguile-piptui.so
CORE_IMPLIB =
CYGWIN := $(findstring CYGWIN,$(shell uname -s))
ifneq ($(CYGWIN),)
CORE_LIB = cygguile-piptui.dll
CORE_IMPLIB = libguile-piptui.dll.a
endif
CORE_C = colors.c bidi.c
CORE_CFLAGS := $(shell $(PKG_CONFIG) fribidi --cflags)
CORE_LIBS := $(shell $(PKG_CONFIG) fribidi --libs) -lm

# libpng, for the image extension.
PNG_CFLAGS = $(shell $(PKG_CONFIG) libpng --cflags)
PNG_LIBS = $(shell $(PKG_CONFIG) libpng --libs)

# The image extension of (pip-tui image): built by `make` when libpng
# is installed.  Without it, (pip-tui image) loads but cannot load or
# render an image.
IMAGE_FOUND := $(shell $(PKG_CONFIG) --exists libpng && echo yes)
IMAGE_LIB = piptui-image.so
IMAGE_C = image.c

# libpulse: with it, the audio engine plays through the sound server.
PULSE_FOUND := $(shell $(PKG_CONFIG) --exists libpulse && echo yes)

# guile-sqlite3 is a Scheme module, so it is found by loading it.
# A guile-sqlite3 new enough to have sqlite-autocommit?.
SQLITE_FOUND := $(shell $(GUILE) -c '(use-modules (sqlite3)) (exit (defined? (quote sqlite-autocommit?)))' >/dev/null 2>&1 && echo yes)
# The audio engine of (pip-tui audio): built by `make` and `make audio`
# when libsndfile and libsamplerate are installed.  Without them,
# (pip-tui audio) still loads and its procedures do nothing.
ENGINE_FOUND := $(shell $(PKG_CONFIG) --exists sndfile samplerate && echo yes)
ENGINE_LIB = piptui-audio.so
# With libpulse as well, it plays through the sound server.
ENGINE_C = audio-engine.c audio-chiptune.c audio-guile.c audio-pulse.c
ENGINE_PKGS = sndfile samplerate $(if $(filter yes,$(PULSE_FOUND)),libpulse)
ENGINE_CFLAGS = $(shell $(PKG_CONFIG) $(ENGINE_PKGS) --cflags) \
 $(if $(filter yes,$(PULSE_FOUND)),-DHAVE_PULSE)
ENGINE_LIBS = $(shell $(PKG_CONFIG) $(ENGINE_PKGS) --libs) -lpthread -lm

################################################################
# SCHEME MODULES

# Modules that do not need guile-ncurses to compile or load.
CORE_SCM = \
 typecheck.scm \
 data-lib.scm \
 time.scm \
 unistring.scm \
 fribidi.scm \
 string-lib.scm \
 hotspot.scm \
 coords.scm \
 event.scm \
 action.scm \
 action-map.scm \
 pip-color-names.scm \
 gpsd.scm

# Modules that need guile-ncurses.
TUI_SCM = \
 border.scm \
 pip-colors.scm \
 render-lib.scm \
 tui-action.scm \
 tui-widget.scm \
 tui-label.scm \
 tui-typewriter.scm \
 tui-progress-bar.scm \
 tui-terminal.scm \
 tui-menubar.scm \
 tui-list-menu.scm \
 tui-button.scm \
 tui-dialog.scm \
 tui-notebook.scm \
 tui-entry.scm \
 tui-text-area.scm \
 tui-form.scm \
 pip-tui.scm

# Audio, which works with or without the PulseAudio extension.
AUDIO_SCM = audio.scm chiptune.scm radio.scm

# Images drawn with sextant characters, which work with or without the
# image extension, and the widgets that draw them.
PICTURE_SCM = image.scm tui-image.scm

# Database queries in menus, built only if guile-sqlite3 is installed.
SQLITE_SCM = sqlite-menu.scm

CORE_GO = $(CORE_SCM:.scm=.go)
TUI_GO = $(TUI_SCM:.scm=.go)
AUDIO_GO = $(AUDIO_SCM:.scm=.go)
PICTURE_GO = $(PICTURE_SCM:.scm=.go)
SQLITE_GO = $(SQLITE_SCM:.scm=.go)

################################################################
# TARGETS

all: core tui audio pictures sqlite

core: $(CORE_LIB) $(CORE_GO)

tui: core $(TUI_GO)

AUDIO_LIBS =
ifeq ($(ENGINE_FOUND),yes)
AUDIO_LIBS += $(ENGINE_LIB)
endif

audio: core $(AUDIO_LIBS) $(AUDIO_GO)
ifneq ($(ENGINE_FOUND),yes)
	@echo "libsndfile or libsamplerate not found: building (pip-tui audio) without sound"
else ifneq ($(PULSE_FOUND),yes)
	@echo "libpulse not found: building (pip-tui audio) without the sound server"
endif

PICTURE_LIBS =
ifeq ($(IMAGE_FOUND),yes)
PICTURE_LIBS += $(IMAGE_LIB)
endif

pictures: tui $(PICTURE_LIBS) $(PICTURE_GO)
ifneq ($(IMAGE_FOUND),yes)
	@echo "libpng not found: building (pip-tui image) without the image extension"
endif

ifeq ($(SQLITE_FOUND),yes)
sqlite: tui $(SQLITE_GO)
else
sqlite:
	@echo "guile-sqlite3 with sqlite-autocommit? not found: not building (pip-tui sqlite-menu)"
endif

ifneq ($(CYGWIN),)
$(CORE_LIB): $(CORE_C:.c=.o)
	$(CC) $(LDFLAGS) -o $@ -Wl,--out-implib=$(CORE_IMPLIB) \
	 -Wl,--export-all-symbols -Wl,--enable-auto-import \
	 -Wl,--whole-archive $^ -Wl,--no-whole-archive \
	 $(GUILE_LIBS) $(CORE_LIBS)
else
$(CORE_LIB): $(CORE_C:.c=.o)
	$(CC) $(LDFLAGS) $^ $(GUILE_LIBS) $(CORE_LIBS) -o $@
endif

$(IMAGE_LIB): $(IMAGE_C:.c=.o)
	$(CC) $(LDFLAGS) $^ $(GUILE_LIBS) $(PNG_LIBS) -lm -o $@

image.o: image.c visibility.h
	$(CC) $(CPPFLAGS) $(CFLAGS) $(PNG_CFLAGS) -c $< -o $@

$(ENGINE_LIB): $(ENGINE_C:.c=.o)
	$(CC) $(LDFLAGS) $^ $(GUILE_LIBS) $(ENGINE_LIBS) -o $@

bidi.o: bidi.c bidi.h visibility.h
	$(CC) $(CPPFLAGS) $(CFLAGS) $(CORE_CFLAGS) -c $< -o $@

colors.o: colors.c colors.h
	$(CC) $(CPPFLAGS) $(CFLAGS) -c $< -o $@

audio-engine.o: audio-engine.c audio-engine.h audio-chiptune.h
	$(CC) $(CPPFLAGS) $(CFLAGS) $(ENGINE_CFLAGS) -c $< -o $@

audio-chiptune.o: audio-chiptune.c audio-chiptune.h audio-engine.h
	$(CC) $(CPPFLAGS) $(CFLAGS) $(ENGINE_CFLAGS) -c $< -o $@

audio-guile.o: audio-guile.c audio-engine.h audio-chiptune.h audio-pulse.h visibility.h
	$(CC) $(CPPFLAGS) $(CFLAGS) -c $< -o $@

audio-pulse.o: audio-pulse.c audio-pulse.h audio-engine.h
	$(CC) $(CPPFLAGS) $(CFLAGS) $(ENGINE_CFLAGS) -c $< -o $@

%.go: %.scm
	$(SCM_ENV) $(GUILD) compile $(SCMFLAGS) -o $@ $<

# Module dependencies, so that imported modules are compiled first.
time.go typecheck.go pip-color-names.go gpsd.go:
data-lib.go: typecheck.go
unistring.go: typecheck.go
fribidi.go: $(CORE_LIB)
string-lib.go: typecheck.go unistring.go fribidi.go
hotspot.go: string-lib.go typecheck.go
coords.go: typecheck.go
event.go: typecheck.go
action.go: typecheck.go
action-map.go: typecheck.go action.go event.go
border.go:
pip-colors.go: pip-color-names.go typecheck.go $(CORE_LIB)
render-lib.go: border.go coords.go pip-color-names.go pip-colors.go string-lib.go typecheck.go
tui-action.go: typecheck.go pip-color-names.go time.go action-map.go event.go
tui-widget.go: coords.go action.go event.go render-lib.go pip-color-names.go border.go typecheck.go
tui-label.go: render-lib.go tui-widget.go typecheck.go
tui-typewriter.go: coords.go event.go pip-colors.go string-lib.go tui-action.go tui-widget.go typecheck.go
tui-progress-bar.go: string-lib.go pip-color-names.go coords.go render-lib.go tui-widget.go typecheck.go
tui-terminal.go: data-lib.go time.go hotspot.go coords.go event.go pip-color-names.go render-lib.go tui-widget.go tui-typewriter.go typecheck.go
tui-menubar.go: data-lib.go event.go tui-action.go tui-widget.go tui-label.go typecheck.go
tui-list-menu.go: data-lib.go string-lib.go coords.go event.go pip-colors.go pip-color-names.go tui-action.go tui-widget.go typecheck.go
tui-button.go: string-lib.go coords.go event.go pip-colors.go tui-action.go tui-widget.go typecheck.go
tui-dialog.go: pip-colors.go string-lib.go coords.go event.go action-map.go render-lib.go tui-action.go tui-widget.go tui-button.go typecheck.go
tui-notebook.go: string-lib.go coords.go event.go action-map.go pip-colors.go pip-color-names.go tui-action.go tui-widget.go tui-button.go typecheck.go
tui-entry.go: string-lib.go coords.go event.go pip-colors.go tui-action.go tui-widget.go typecheck.go
tui-text-area.go: string-lib.go coords.go event.go pip-colors.go tui-action.go tui-widget.go tui-button.go tui-entry.go typecheck.go
tui-form.go: string-lib.go pip-colors.go pip-color-names.go typecheck.go
pip-tui.go: action.go action-map.go event.go tui-action.go tui-widget.go border.go pip-colors.go pip-color-names.go tui-label.go tui-typewriter.go tui-progress-bar.go tui-terminal.go tui-menubar.go tui-list-menu.go tui-button.go tui-dialog.go tui-notebook.go tui-entry.go tui-text-area.go tui-form.go
sqlite-menu.go: time.go event.go action.go tui-list-menu.go typecheck.go
audio.go: action.go event.go typecheck.go
chiptune.go: audio.go typecheck.go
radio.go: audio.go chiptune.go typecheck.go
image.go: typecheck.go
gpsd.go: typecheck.go
tui-image.go: coords.go event.go pip-colors.go pip-color-names.go image.go tui-action.go tui-widget.go typecheck.go

check: all
	$(SCM_ENV) $(GUILE) ../tests/run-tests.scm

check-core: core
	$(SCM_ENV) $(GUILE) ../tests/run-tests.scm --core

install: installdirs all
	$(INSTALL_DATA) $(CORE_SCM) $(TUI_SCM) $(AUDIO_SCM) $(PICTURE_SCM) $(DESTDIR)$(pkgguilesitedir)
	$(INSTALL_DATA) $(CORE_GO) $(TUI_GO) $(AUDIO_GO) $(PICTURE_GO) $(DESTDIR)$(pkgguileobjectdir)
	$(INSTALL_DATA) $(CORE_LIB) $(DESTDIR)$(guileextensiondir)
ifeq ($(ENGINE_FOUND),yes)
	$(INSTALL_DATA) $(ENGINE_LIB) $(DESTDIR)$(guileextensiondir)
endif
ifeq ($(IMAGE_FOUND),yes)
	$(INSTALL_DATA) $(IMAGE_LIB) $(DESTDIR)$(guileextensiondir)
endif
ifeq ($(SQLITE_FOUND),yes)
	$(INSTALL_DATA) $(SQLITE_SCM) $(DESTDIR)$(pkgguilesitedir)
	$(INSTALL_DATA) $(SQLITE_GO) $(DESTDIR)$(pkgguileobjectdir)
endif

uninstall:
	-rm -f $(DESTDIR)$(pkgguilesitedir)/*.scm
	-rm -f $(DESTDIR)$(pkgguileobjectdir)/*.go
	-rm -f $(DESTDIR)$(guileextensiondir)/$(CORE_LIB)
	-rm -f $(DESTDIR)$(guileextensiondir)/piptui-png.so
	-rm -f $(DESTDIR)$(guileextensiondir)/piptui-audio.so
	-rm -f $(DESTDIR)$(guileextensiondir)/piptui-image.so
	-rmdir $(DESTDIR)$(pkgguilesitedir)
	-rmdir $(DESTDIR)$(pkgguileobjectdir)

clean:
	-rm -f *.so *.dll *.dll.a *.o *.go

TAGS: $(CORE_C) $(IMAGE_C) $(ENGINE_C) $(CORE_SCM) $(TUI_SCM) $(AUDIO_SCM) $(PICTURE_SCM) $(SQLITE_SCM)
	etags -o $@ $^

installdirs:
	for dir in "$(DESTDIR)$(pkgguilesitedir)" "$(DESTDIR)$(pkgguileobjectdir)" "$(DESTDIR)$(guileextensiondir)"; do \
	  test -z "$$dir" || $(MKDIR) -p "$$dir"; \
	done

.PHONY: all core tui audio pictures sqlite check check-core install uninstall clean installdirs
