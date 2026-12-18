src := shell("cabal list-bin simula:simula-plugin")

# Build the plugin and install it into godot/bin/<os>.
build:
    python3 ./scripts/build.py --source {{src}}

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

bench: build
    python3 ./scripts/bench.py

# Remove the installed plugin libraries.
clean:
    rm --force godot/bin/linux/*.so

# Watch the plugin and the library with ghcid.
watch:
    ghcid --command="cabal repl all --enable-multi-repl --repl-options=-fobject-code"

# Build the scene without a headset or a window, and check it. The output is
# checked too, as Godot also exits with 0 when the extension fails to load.
smoke: build
    python3 ./scripts/smoke.py

# Checks that the keys of a keyboard reach the game on the headless display server,
# which hears of none from the engine: a keyboard is made with uinput and presses Super,
# Shift and Escape, which quits the game, and the game has to quit with the exit code 0.
# It needs a seat which no compositor holds (a tty, say), write access to /dev/uinput and
# the patched Godot (GODOT=<that godot>), and is skipped, with the reason, without them.
# Do not run it on a desktop: the keyboard is a real one for the compositor of the desktop.
test-keys: build
    python3 ./scripts/test_keys.py

# Shows the windows of real Wayland clients with a real GPU, and checks that they
# are drawn. It opens a window of the game on the desktop and needs a GPU, so it
# cannot run in CI. Clients: foot (shared memory), vkcube (a DMA-BUF of Vulkan),
# es2gears_wayland (a DMA-BUF of OpenGL ES), and both again with the DMA-BUFs copied
# through the CPU (see scripts/smoke_gpu.py for what is compared). Without a host display
# (on a tty, say) it needs a Godot patched to take a rendering driver: run it with
# GODOT=<that godot> GODOT_ARGS="--rendering-driver vulkan".
smoke-gpu: build
    python3 ./scripts/smoke_gpu.py

