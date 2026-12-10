#!/bin/sh
# Build pip-tui and test it, as the CI does, in the image of
# ci/Dockerfile or anywhere with the same libraries.  Run from the top
# of the source tree:
#
#   ci/run-ci.sh
#
# It starts a PulseAudio server with a null sink, if none is running,
# so that the audio tests and the demos have somewhere to play; builds
# everything; runs `make check`; runs the gpsd demo, which needs no
# terminal; and runs the other demos in tmux with ci/run-demos.sh.

set -eu

section() {
    echo
    echo "==== $1"
}

section "Sound server"
if pactl info >/dev/null 2>&1; then
    echo "one is running"
else
    pulseaudio --daemonize=yes --exit-idle-time=-1 -n \
        --load="module-null-sink sink_name=null" \
        --load="module-native-protocol-unix" 2>/dev/null || true
    # Wait for it to answer.
    i=0
    while ! pactl info >/dev/null 2>&1 && [ "$i" -lt 50 ]; do
        sleep 0.1
        i=$((i + 1))
    done
    if pactl info >/dev/null 2>&1; then
        echo "started, with a null sink"
    else
        echo "none could be started: the audio tests that need one are skipped"
    fi
fi

section "Build"
make clean >/dev/null
make

section "make check"
make check

section "gpsd demo, with no gpsd"
out=$(./uninstalled-env guile examples/gpsd-demo.scm 2>&1)
echo "$out" | tail -1
echo "$out" | grep -q "No gpsd answered"

section "Demos"
ci/run-demos.sh

section "Done"
