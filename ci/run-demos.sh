#!/bin/sh
# Run the demos in tmux, as a person would: start each in an 80 x 30
# xterm-256color terminal, wait for something it should draw, send the
# keys that end it, and check that it ends of itself with status 0.
#
# Run from the top of the source tree, after `make`:
#   ci/run-demos.sh            every demo
#   ci/run-demos.sh NAME...    only these, such as tui-label-demo
#
# A failure prints the screen as it was.  The demos that make sound
# want a sound server; without one they run silently.

set -u

top=$(pwd)
out=$(mktemp -d)
session=pip-tui-demo
failures=0
ran=0

# A screen of the demo running in the session.
screen() {
    tmux capture-pane -p -t "$session" 2>/dev/null
}

# Wait up to SECONDS for TEXT on the screen.
wait_for_text() {
    text=$1 seconds=$2
    i=0
    while [ "$i" -lt $((seconds * 10)) ]; do
        if screen | grep -F -q -- "$text"; then
            return 0
        fi
        sleep 0.1
        i=$((i + 1))
    done
    return 1
}

# Wait up to SECONDS for the demo to end; its status is then in
# $out/status.
wait_for_exit() {
    seconds=$1
    i=0
    while [ "$i" -lt $((seconds * 10)) ]; do
        [ -s "$out/status" ] && return 0
        sleep 0.1
        i=$((i + 1))
    done
    return 1
}

fail() {
    echo "FAIL $name: $1"
    echo "---- screen ----"
    cat "$out/screen" 2>/dev/null
    echo "----------------"
    failures=$((failures + 1))
}

# demo NAME TEXT KEY...
#   Start examples/NAME.scm, wait for TEXT, then send each KEY, a tmux
#   key name such as q, Enter or Tab, or "sleep:N" to wait N seconds.
#   TEXT "-" waits for nothing.  The demo must then end with status 0.
demo() {
    name=$1 text=$2
    shift 2
    case " ${ONLY:-} " in
        "  ") ;;
        *" $name "*) ;;
        *) return 0 ;;
    esac
    ran=$((ran + 1))
    rm -f "$out/status" "$out/screen"
    tmux kill-session -t "$session" 2>/dev/null
    tmux -f /dev/null new-session -d -s "$session" -x 80 -y 30 \
        "cd '$top' && TERM=xterm-256color LC_ALL=C.UTF-8 ./uninstalled-env guile examples/$name.scm 2>'$out/stderr'; echo \$? > '$out/status'; sleep 600"
    if [ "$text" != "-" ] && ! wait_for_text "$text" 30; then
        screen > "$out/screen"
        fail "\"$text\" was never drawn"
        cat "$out/stderr"
        tmux kill-session -t "$session" 2>/dev/null
        return
    fi
    for key in "$@"; do
        case $key in
            sleep:*) sleep "${key#sleep:}" ;;
            *) tmux send-keys -t "$session" "$key"; sleep 0.3 ;;
        esac
    done
    if ! wait_for_exit 60; then
        screen > "$out/screen"
        fail "it did not end"
    elif [ "$(cat "$out/status")" != 0 ]; then
        screen > "$out/screen"
        fail "it ended with status $(cat "$out/status")"
        cat "$out/stderr"
    else
        echo "ok   $name"
    fi
    tmux kill-session -t "$session" 2>/dev/null
}

ONLY="$*"

demo tui-label-demo            "how hard you can" x
demo tui-label-resize          "ate a carrot"
demo tui-progress-bar-demo     "HAPPINESS"
demo highlight-test            "how hard you can" x
demo color-table               "COLOR TABLE"      x sleep:1 x
demo color-names-table         "SLATEBLUE3"       x
demo tui-menubar-demo          "SNORE"            x
demo tui-focus-demo            "INVENTORY"        Down Enter q
demo tui-list-menu-demo        "Syrette"          Down Down q
demo tui-info-menu-demo        "Strength"         Tab Down q
demo tui-notebook-demo         "SHELTER 9"        End q
demo tui-dialog-demo           "Locked door"      Enter sleep:1 Escape q
demo tui-text-entry-demo       "Fill in a form"   h i Enter Tab Tab Tab Tab Tab Enter
demo tui-terminal-demo         "ROWLAND"          Enter sleep:1 Enter
demo tui-typewriter-demo       "PIP-TUI UNIFIED"  x sleep:1 1 sleep:1 x q
demo audio-demo                "HELLO"            Enter sleep:1 Enter
demo wrist-computer-demo       "STATUS"           2 3 4 1 q
demo tui-image-demo            "q quits"          Right d sleep:2 d q
demo sqlite-menu-demo          "Energy cell"      a q

rm -rf "$out"
echo "$ran demo(s), $failures failure(s)"
[ "$failures" -eq 0 ]
