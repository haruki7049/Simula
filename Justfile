src := shell("cabal list-bin simula:simula-plugin")

# Build the plugin and install it into godot/bin/<os>.
build: && install-plugin
    cabal build all

# Copy the plugin into godot/bin/linux.
[linux]
install-plugin:
    cp {{src}} ./godot/bin/linux

# Build and run the game.
run: build
    godot --path ./godot

# Build and open the Godot editor.
editor: build
    godot --path ./godot --editor

# Without the extension list, Godot crashes on the first import of a project
# whose extension registers a class (godotengine/godot#111645).
#
# Import the Godot project; required once after a fresh checkout.
import: build
    mkdir -p ./godot/.godot
    echo 'res://simula.gdextension' > ./godot/.godot/extension_list.cfg
    godot --headless --xr-mode off --path ./godot --import

# Run the tests: the pure functions, and the end-to-end tests (simula-e2e), which run the game
# on cage and copy and paste with wl-copy and wl-paste. They need the plugin, which `build`
# installs, and are skipped, with the reason, when cage, Vulkan with llvmpipe, or the like is missing.
test: build
    cabal test all

# Measures what the compositor costs at every scale of the output, by itself: the game runs
# with clients of its own, and a table is made of its log. Nobody has to do anything while it
# runs, and with a headset which is connected it is measured there. bench-scales (1+2+4),
# bench-xr=off (without the headset) and bench-vsync=off are read from SIMULA_DEBUG; it needs a GPU
# and a desktop, so CI does not run it.
bench: build
    cabal bench simula --enable-benchmarks

# Remove the installed plugin libraries.
clean:
    rm --force godot/bin/linux/*.so

# Watch the plugin and the library with ghcid.
watch:
    ghcid --command="cabal repl all --enable-multi-repl --repl-options=-fobject-code"

# Build the scene without a headset or a window, and check it. The output is
# checked too, as Godot also exits with 0 when the extension fails to load.
smoke: build
    #!/usr/bin/env bash
    set -euo pipefail
    log=$(mktemp)
    trap 'rm -f "$log"' EXIT
    SIMULA_DEBUG=smoke godot --headless --xr-mode off --path ./godot --quit-after 1000 2>&1 | tee "$log"
    grep -qF '[SMOKE] PASS' "$log"

# Checks that the keys of a keyboard reach the game on the headless display server,
# which hears of none from the engine: a keyboard is made with uinput and presses Super,
# Shift and Escape, which quits the game, and the game has to quit with the exit code 0.
# It needs a seat which no compositor holds (a tty, say), write access to /dev/uinput and
# the patched Godot (GODOT=<that godot>), and is skipped, with the reason, without them.
# Do not run it on a desktop: the keyboard is a real one for the compositor of the desktop.
test-keys: build
    #!/usr/bin/env bash
    set -uo pipefail
    skip() { echo "test-keys: skipped: $*"; exit 0; }
    fail() {
      local kept=${TMPDIR:-/tmp}/simula-test-keys.log
      cp "$log" "$kept"
      echo "test-keys: FAILED: $*"
      echo "--- the whole log of the game is in $kept ---"
      echo "--- what the log says of the keyboard which the test made, and of the seat ---"
      grep -n -F -e simula-test-keys -e "device key" -e "[libseat]" -e "Quit is pressed" "$kept" | tail -n 30
      echo "--- end of the log of the game ---"
      tail -n 15 "$kept"
      exit 1
    }
    [ -w /dev/uinput ] || skip "/dev/uinput cannot be written, so no keyboard can be made"
    python3 -c 'import evdev' 2>/dev/null || skip "python3 with evdev is not found; enter the development shell"
    [ -z "${WAYLAND_DISPLAY:-}${DISPLAY:-}" ] || skip "a display is set (WAYLAND_DISPLAY or DISPLAY): this is a desktop, whose compositor would take the keys; run it on a tty"
    godot=${GODOT:-godot}
    log=$(mktemp)
    game=""
    # The game runs in a process group of its own (set -m), which is killed as a whole: libseat
    # forks an embedded seatd from the game, which a kill of the game alone would leave behind
    set -m
    trap '[ -z "$game" ] || kill -9 -- "-$game" 2>/dev/null; rm -f "$log"' EXIT
    # HSLIBINPUT_DEBUG: the log of libseat and libinput tells what became of the keyboard
    SIMULA_DEBUG=keys HSLIBINPUT_DEBUG=1 "$godot" --display-driver headless --rendering-driver vulkan --path ./godot --xr-mode off --quit-after 100000 >"$log" 2>&1 &
    game=$!
    # Waits up to the given number of seconds for the pattern to appear in the log
    wait_for() {
      local i
      for i in $(seq 1 $(($2 * 10))); do
        grep -qF "$1" "$log" && return 0
        kill -0 "$game" 2>/dev/null || return 1
        sleep 0.1
      done
      return 1
    }
    wait_for "Listening on" 30 || fail "the game does not listen"
    grep -qF "Could not open a seat" "$log" && skip "no seat can be opened: $(grep -F 'Could not open a seat' "$log")"
    wait_for "The keyboards of the seat are read with libinput" 5 || fail "the game does not read the keyboards of the seat"
    python3 - "$log" <<'PY'
    import sys
    import time
    from evdev import UInput, ecodes as e

    keys = [e.KEY_LEFTMETA, e.KEY_LEFTSHIFT, e.KEY_ESC]
    # udev takes a device for a keyboard (ID_INPUT_KEYBOARD), which libinput needs, only if it
    # has the keys of a real one, not just the three which are pressed
    with UInput({e.EV_KEY: list(range(1, 249))}, name="simula-test-keys") as keyboard:
        # libinput hears of the new device through udev, which takes a while: wait until the log
        # of the game says that it has the keyboard
        for _ in range(100):
            with open(sys.argv[1], errors="replace") as log:
                if "simula-test-keys: device is a keyboard" in log.read():
                    break
            time.sleep(0.1)
        time.sleep(0.5)
        for key in keys:
            keyboard.write(e.EV_KEY, key, 1)
            keyboard.syn()
            time.sleep(0.05)
        for key in reversed(keys):
            keyboard.write(e.EV_KEY, key, 0)
            keyboard.syn()
            time.sleep(0.05)
        time.sleep(0.5)
    PY
    for _ in $(seq 1 100); do
      kill -0 "$game" 2>/dev/null || break
      sleep 0.1
    done
    kill -0 "$game" 2>/dev/null && fail "the game is still running 10 seconds after Super, Shift and Escape"
    wait "$game"
    status=$?
    game=""
    [ "$status" -eq 0 ] || fail "the game quit with the exit code $status"
    grep -qF "Quit is pressed" "$log" || fail "the game quit, but not by Quit"
    echo "test-keys: ok: Super, Shift and Escape quit the game with the exit code 0"

# Shows the windows of real Wayland clients with a real GPU, and checks that they
# are drawn. It opens a window of the game on the desktop and needs a GPU, so it
# cannot run in CI. Clients: foot (shared memory), vkcube (a DMA-BUF of Vulkan),
# es2gears_wayland (a DMA-BUF of OpenGL ES), and both again with the DMA-BUFs copied
# through the CPU. Each is recorded as a sequence of PNG files, and the pictures are
# compared: with a window and without, and, for the clients which move, now and a
# little later. A window which does not move has to say in the log why not.
#
# Without a host display (on a tty, say) the plugin starts the game on the headless
# display server, which needs a Godot patched to take a rendering driver. Run it with
# GODOT=<that godot> GODOT_ARGS="--rendering-driver vulkan"; the clipboard errors which
# the headless display server logs are not counted as errors.
smoke-gpu: build
    #!/usr/bin/env bash
    set -uo pipefail
    for tool in foot vkcube es2gears_wayland; do
      command -v "$tool" >/dev/null || { echo "smoke-gpu: $tool is not found; enter the development shell"; exit 1; }
    done
    godot=${GODOT:-godot}
    read -r -a godot_args <<<"${GODOT_ARGS:-}"
    work=$(mktemp -d)
    trap 'rm -rf "$work"' EXIT
    failures=0
    ok() { echo "[SMOKE-GPU] ok: $*"; }
    fail() { echo "[SMOKE-GPU] FAILED: $*"; failures=$((failures + 1)); }

    # The newest picture of a recording, and the one the given number of pictures before it
    frame() { ls "$1"/frame*.png | sort | tail -n "$2" | head -n 1; }
    # Whether the picture of a recording has changed: the newest is compared with some
    # which are older. A window which is copied through the CPU is updated rarely, so
    # two pictures which are close may be the same.
    changes() {
      local newest older
      newest=$(frame "$1" 1)
      for older in 15 30 60 90; do
        cmp -s "$newest" "$(frame "$1" "$older")" || return 0
      done
      return 1
    }
    # Waits up to the given number of seconds for the pattern to appear in the file
    wait_for() {
      for ((i = 0; i < $3 * 10; i++)); do grep -q -- "$1" "$2" && return 0; sleep 0.1; done
      return 1
    }
    # Looks for errors of the engine in the first lines of a log
    clean() { ! head -n "$2" "$1" | grep -v '^ERROR: Clipboard is not supported by this display server' | grep -qE '^(ERROR|SCRIPT ERROR)'; }

    # Without a client: starts, listens and quits on its own
    dir=$work/baseline; mkdir -p "$dir"
    DEBUG=1 "$godot" "${godot_args[@]}" --path ./godot --xr-mode off --write-movie "$dir/frame.png" --fixed-fps 30 --quit-after 90 >"$dir/godot.log" 2>&1
    [ $? -eq 0 ] && ok "baseline: the game quits on its own" || fail "baseline: the game does not quit with exit code 0"
    grep -q "Listening on" "$dir/godot.log" && ok "baseline: the compositor listens" || fail "baseline: the compositor does not listen"
    clean "$dir/godot.log" "$(wc -l <"$dir/godot.log")" && ok "baseline: no errors" || fail "baseline: errors in the log"
    baseline=$(frame "$dir" 1)

    # With a client: name, mode of the DMA-BUFs, how the window is told to be shown, whether it moves, the client
    scenario() {
      local name=$1 mode=$2 kind=$3 moves=$4
      shift 4
      local dir=$work/$name; mkdir -p "$dir"
      local debug=""; [ "$mode" = copy ] && debug=dmabuf=copy
      SIMULA_DEBUG=$debug DEBUG=1 "$godot" "${godot_args[@]}" --path ./godot --xr-mode off --write-movie "$dir/frame.png" --fixed-fps 30 --quit-after 100000 >"$dir/godot.log" 2>&1 &
      local godot_pid=$!
      if ! wait_for "Listening on" "$dir/godot.log" 30; then
        fail "$name: the compositor does not listen"; kill -9 "$godot_pid" 2>/dev/null; wait "$godot_pid" 2>/dev/null; return
      fi
      local socket
      socket=$(sed -n 's/.*Listening on \([^.]*\)\..*/\1/p' "$dir/godot.log" | head -n 1)
      WAYLAND_DISPLAY=$socket timeout 90 "$@" >"$dir/client.log" 2>&1 &
      local client_pid=$!
      if wait_for "Window 1:" "$dir/godot.log" 30; then
        # Lets the window be drawn for a while
        sleep 4
      fi
      local lines
      lines=$(wc -l <"$dir/godot.log")
      kill -INT "$godot_pid" 2>/dev/null
      for ((i = 0; i < 50; i++)); do kill -0 "$godot_pid" 2>/dev/null || break; sleep 0.1; done
      kill -9 "$godot_pid" 2>/dev/null
      kill "$client_pid" 2>/dev/null
      wait "$godot_pid" "$client_pid" 2>/dev/null

      if grep -q "Window 1: .* pixels $kind" "$dir/godot.log"; then ok "$name: the window is shown $kind"; else fail "$name: the window is not shown $kind"; fi
      clean "$dir/godot.log" "$lines" && ok "$name: no errors" || fail "$name: errors in the log"
      if cmp -s "$(frame "$dir" 1)" "$baseline"; then fail "$name: the picture is the same as without a window"; else ok "$name: the picture has the window"; fi
      if [ "$moves" = yes ]; then
        if changes "$dir"; then ok "$name: the picture changes"; else fail "$name: the picture does not change"; fi
      elif [ "$moves" = explained ]; then
        # A window which does not change has to say why in the log
        if changes "$dir"; then
          ok "$name: the picture changes"
        elif grep -q "cannot be copied" "$dir/godot.log"; then
          ok "$name: the picture does not change, and the log says why"
        else
          fail "$name: the picture does not change, and the log does not say why"
        fi
      fi
    }

    scenario foot import "in shared memory" no foot -e sh -c 'ls --color=always /; sleep 60'
    scenario vkcube import "as a DMA-BUF" yes vkcube
    scenario es2gears import "as a DMA-BUF" yes es2gears_wayland
    scenario es2gears-copy copy "in shared memory" yes es2gears_wayland
    scenario vkcube-copy copy "in shared memory" explained vkcube

    if [ "$failures" -eq 0 ]; then echo "[SMOKE-GPU] PASS"; else echo "[SMOKE-GPU] FAIL ($failures)"; exit 1; fi
