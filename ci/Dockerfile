# syntax=docker/dockerfile:1
# The image pip-tui's CI builds and tests in: Ubuntu 24.04 with every
# library pip-tui uses, guile-ncurses and guile-sqlite3 built from
# spk121's forks, a sound server for the audio tests, ffmpeg for the
# stream tests, two more locales for the list menu's tests, and tmux
# for running the demos.
#
# The pip-tui source is not in the image; mount it and run ci/run-ci.sh:
#
#   docker build -t pip-tui-ci ci
#   docker run --rm -v "$PWD":/src -w /src pip-tui-ci ci/run-ci.sh
#
# GUILE_NCURSES_REF and GUILE_SQLITE3_REF choose what to build from the
# forks: a branch, a tag or a commit.

FROM ubuntu:24.04

ENV DEBIAN_FRONTEND=noninteractive \
    LC_ALL=C.UTF-8 \
    LANG=C.UTF-8 \
    TERM=xterm-256color

RUN apt-get update && apt-get install -y --no-install-recommends \
        autoconf automake build-essential ca-certificates gettext git \
        libtool make pkg-config texinfo \
        guile-3.0 guile-3.0-dev \
        libncurses-dev ncurses-term \
        libunistring-dev libfribidi-dev \
        libpulse-dev libsndfile1-dev libsamplerate0-dev \
        libpng-dev libsqlite3-dev \
        pulseaudio pulseaudio-utils ffmpeg tmux locales \
    && rm -rf /var/lib/apt/lists/*

# The list menu's tests of alphabetical order in other languages want
# these locales, and are skipped without them.
RUN sed -i -e 's/^# *\(sv_SE.UTF-8\)/\1/' -e 's/^# *\(de_DE.UTF-8\)/\1/' /etc/locale.gen \
    && locale-gen

# ci/clone-dep NAME DIR clones spk121's NAME, with the token in the
# build secret deps_token if there is one.
COPY clone-dep /usr/local/bin/clone-dep

ARG GUILE_NCURSES_REF=master
RUN --mount=type=secret,id=deps_token,required=false \
    clone-dep guile-ncurses /tmp/guile-ncurses \
    && cd /tmp/guile-ncurses \
    && git checkout "$GUILE_NCURSES_REF" \
    && ./bootstrap \
    && ./configure --prefix=/usr --with-ncursesw \
    && make -j"$(nproc)" \
    && make install \
    && ldd "$(find /usr/lib -name libguile-ncurses.so | head -1)" | grep -q libncursesw \
    && rm -rf /tmp/guile-ncurses

ARG GUILE_SQLITE3_REF=master
RUN --mount=type=secret,id=deps_token,required=false \
    clone-dep guile-sqlite3 /tmp/guile-sqlite3 \
    && cd /tmp/guile-sqlite3 \
    && git checkout "$GUILE_SQLITE3_REF" \
    && autoreconf -vi \
    && ./configure --prefix=/usr \
    && make \
    && make install \
    && rm -rf /tmp/guile-sqlite3

# Both load, from where pip-tui will look for them.
RUN guile -c '(use-modules (ncurses curses) (sqlite3))'
