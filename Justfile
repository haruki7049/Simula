# Build the plugin and install it into godot/bin/<os>.
build:
    cabal run simula-buildscripts -- build

# Build and run the game.
run: build
    cabal run simula-buildscripts -- run

# Build and open the Godot editor.
editor: build
    cabal run simula-buildscripts -- editor

# Without the extension list, Godot crashes on the first import of a project
# whose extension registers a class (godotengine/godot#111645).
#
# Import the Godot project; required once after a fresh checkout.
import: build
    cabal run simula-buildscripts -- import

# Run the tests: the pure functions, and the end-to-end tests (simula-e2e), which run the game
# on cage and copy and paste with wl-copy and wl-paste. They need the plugin, which `build`
# installs, and are skipped, with the reason, when cage, Vulkan with llvmpipe, or the like is missing.
[doc("Run the tests: the pure functions and the end-to-end tests (simula-e2e).")]
test: build
    cabal run simula-buildscripts -- test

# Measures what the compositor costs at every scale of the output (_outputScale 1, 2 and 4), by
# itself: the game runs with clients of its own (foot, vkcube and Chromium, which is also started
# again and again with a page which draws in bursts), puts their windows near, at the usual
# distance and far, and two tables are made of its log: the frames, the GPU time, the copies and
# the garbage collector of every phase, and what the whole run came to. Nobody has to do anything
# while it runs, which takes about seven minutes for each scale, and with a headset which is
# connected it is measured there. It fails when the table cannot be trusted, and when a client which
# moves stops drawing for two seconds in a row. bench-scales (1+2+4), bench-xr=off (without the
# headset), bench-vsync=off and bench-project are read from SIMULA_DEBUG, and its other entries go to
# the game; it needs a GPU, a desktop, and foot, vkcube and chromium, so CI does not run it.
[doc("Measure what the compositor costs at every scale of the output (needs a GPU and a desktop).")]
bench: build
    cabal run simula-buildscripts -- bench

# Remove the installed plugin libraries.
clean:
    cabal run simula-buildscripts -- clean

# Watch the plugin and the library with ghcid.
watch:
    cabal run simula-buildscripts -- watch

# Build the scene without a headset or a window, and check it. The output is
# checked too, as Godot also exits with 0 when the extension fails to load.
[doc("Build the scene without a headset or a window, and check it.")]
smoke: build
    cabal run simula-buildscripts -- smoke

# Checks that the keys of a keyboard reach the game on the headless display server,
# which hears of none from the engine: a keyboard is made with uinput and presses Super,
# Shift and Escape, which quits the game, and the game has to quit with the exit code 0.
# It needs a seat which no compositor holds (a tty, say), write access to /dev/uinput and
# the patched Godot (GODOT=<that godot>), and is skipped, with the reason, without them.
# Do not run it on a desktop: the keyboard is a real one for the compositor of the desktop.
[doc("Check that the keys of a keyboard reach the game on the headless display server (on a tty).")]
test-keys: build
    cabal run simula-buildscripts -- test-keys

# Shows the windows of real Wayland clients with a real GPU, and checks that they
# are drawn. It opens a window of the game on the desktop and needs a GPU, so it
# cannot run in CI. Clients: foot (shared memory), vkcube (a DMA-BUF of Vulkan),
# es2gears_wayland (a DMA-BUF of OpenGL ES), and both again with the DMA-BUFs copied
# through the CPU (see packages/simula-buildscripts/Scripts/SmokeGpu.hs for what is
# compared). Without a host display (on a tty, say) it needs a Godot patched to take a
# rendering driver: run it with GODOT=<that godot> GODOT_ARGS="--rendering-driver vulkan".
[doc("Show the windows of real Wayland clients with a real GPU, and check that they are drawn.")]
smoke-gpu: build
    cabal run simula-buildscripts -- smoke-gpu

