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

# Run the test suite of the pure functions.
test:
    cabal test all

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
    SIMULA_SMOKE=1 godot --headless --xr-mode off --path ./godot --quit-after 1000 2>&1 | tee "$log"
    grep -qF '[SMOKE] PASS' "$log"
